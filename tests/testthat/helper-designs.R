# Data and designs shared by the tests. Each one is created when a test first needs it,
# and is then kept, so that every test uses the same designs.

suppressPackageStartupMessages(library(survey))

# devtools loads these files into the package, whose functions only see what comes after it in
# the search path. so survey, which was attached before it, is moved to right after it
if (match("package:survey" , search()) < match("package:convey" , search() , nomatch = 0)) {
  detach("package:survey")
  suppressPackageStartupMessages(library(survey , pos = match("package:convey" , search()) + 1))
}

kept <- new.env()
once <- function(name , value) {
  if (!exists(name , kept , inherits = FALSE)) assign(name , value , kept)
  get(name , kept)
}

# run a call with a fixed seed, and leave the random numbers of the session as they were
with_seed <- function(seed , value) {
  if (!exists(".Random.seed" , globalenv())) set.seed(NULL)
  old <- get(".Random.seed" , globalenv())
  on.exit(assign(".Random.seed" , old , globalenv()))
  set.seed(seed)
  value
}

# the eusilc and ses data of laeken, with names in lower case
laeken_data <- function(name) {
  e <- new.env()
  utils::data(list = name , package = "laeken" , envir = e)
  names(e[[name]]) <- tolower(names(e[[name]]))
  e[[name]]
}

eusilc_data <- function()
  once("eusilc" , {
    x <- laeken_data("eusilc")
    x[vapply(x , is.integer , NA)] <- lapply(x[vapply(x , is.integer , NA)] , as.numeric)
    x
  })

# in a database, size is a reserved word
ses_data <- function()
  once("ses" , {
    x <- laeken_data("ses")
    names(x) <- gsub("size" , "size_" , names(x))
    rownames(x) <- NULL
    x
  })

design_of <- function(name , ...)
  switch(
    name ,
    eusilc = svydesign(ids = ~ rb030 , strata = ~ db040 , weights = ~ rb050 , ...) ,
    ses = svydesign(ids = ~ 1 , weights = ~ weights , ...)
  )
data_of <- function(data) switch(data , eusilc = eusilc_data() , ses = ses_data())

# linearized design, before convey_prep()
raw_design <- function(data = "eusilc")
  once(paste("raw" , data) , design_of(data , data = data_of(data)))

# bootstrap design, before convey_prep(). the replicates are the same in every test.
raw_replicates <- function(data = "eusilc")
  once(
    paste("raw replicates" , data) ,
    with_seed(1 , as.svrepdesign(raw_design(data) , type = "bootstrap" , replicates = 50))
  )

linearized_design <- function(data = "eusilc")
  once(paste("linearized" , data) , convey_prep(raw_design(data)))
replicate_design <- function(data = "eusilc")
  once(paste("replicates" , data) , convey_prep(raw_replicates(data)))

# database-backed copies of the two designs above, for the duration of a function
with_database <- function(data , fun) {
  file <- tempfile(fileext = ".db")
  con <- DBI::dbConnect(RSQLite::SQLite() , file)
  DBI::dbWriteTable(con , data , data_of(data))
  DBI::dbDisconnect(con)

  linearized <- design_of(data , data = data , dbname = file , dbtype = "SQLite")
  r <- raw_replicates(data)
  replicates <-
    svrepdesign(
      weights = switch(data , eusilc = ~ rb050 , ses = ~ weights) ,
      repweights = r$repweights ,
      scale = r$scale ,
      rscales = r$rscales ,
      type = "bootstrap" ,
      combined.weights = FALSE ,
      data = data ,
      dbname = file ,
      dbtype = "SQLite"
    )
  on.exit({
    close(linearized)
    close(replicates)
    unlink(file)
  })
  fun(convey_prep(linearized) , convey_prep(replicates))
}

# design without weights
unweighted_design <- function()
  once("unweighted" , {
    e <- new.env()
    utils::data("api" , package = "survey" , envir = e)
    x <- e$apistrat
    x$sex <- ifelse(x$both == "Yes" , "male" , "female")
    convey_prep(suppressWarnings(svydesign(id = ~ 1 , data = x)))
  })

# a small sample, with 20 replicates, for the tests that run many functions on many designs.
#   y    income of at least 1
#   ym   y with missing values
#   ag   age group
small_data <- function()
  once("small" , {
    x <- eusilc_data()
    x <- x[x$db040 %in% c("Tyrol" , "Vienna" , "Styria" , "Burgenland") ,]
    x <- with_seed(2 , x[sort(sample(nrow(x) , 2500)) ,])
    rownames(x) <- NULL
    x$db040 <- droplevels(x$db040)
    x$y <- pmax(x$eqincome , 1)
    x$ag <- factor(x$age >= 40 , labels = c("young" , "old"))
    x$ym <- x$y
    x$ym[with_seed(3 , sample(nrow(x) , 150))] <- NA
    x
  })

small_design <- function(data = small_data())
  svydesign(ids = ~ rb030 , strata = ~ db040 , weights = ~ rb050 , data = data)
small_replicates <- function(design = small_design() , ...)
  with_seed(4 , as.svrepdesign(design , type = "bootstrap" , replicates = 20 , ...))
small_poststratified <- function(design = small_design())
  postStratify(design , ~ rb090 , data.frame(rb090 = c("male" , "female") , Freq = c(3.2e5 , 3.6e5)))

# the kinds of design, before convey_prep()
small_designs <- function()
  once("small designs" , {
    x <- small_data()
    r <- small_replicates()
    list(
      linearized = small_design() ,
      poststratified = small_poststratified() ,
      replicates = r ,
      uncompressed = small_replicates(compress = FALSE) ,
      combined = suppressWarnings(svrepdesign(
        data = x ,
        weights = ~ rb050 ,
        repweights = as.matrix(r$repweights) * x$rb050 ,
        type = "bootstrap" ,
        combined.weights = TRUE ,
        scale = r$scale ,
        rscales = r$rscales ,
        mse = r$mse
      ))
    )
  })
small_prepared <- function() once("small prepared" , lapply(small_designs() , convey_prep))
has_replicates <- function(design) inherits(design , "svyrep.design")
