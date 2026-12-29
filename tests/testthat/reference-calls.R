# The calls compared with version 1.0.1 of the package, on the data used by the tests.
#
# The file reference-1.0.1.rds has the results of version 1.0.1, computed with these calls.
# For each function, design and domain, it has the estimates, the covariance matrix, the
# design effect, the threshold, and a summary of the linearized variable.

data(eusilc , package = "laeken" , envir = environment())
names(eusilc) <- tolower(names(eusilc))
n <- nrow(eusilc)
set.seed(20261222)

# strictly positive incomes, for the measures that use logarithms
eusilc$ypos <- pmax(eusilc$eqincome , 1)

# incomes with missing values
eusilc$ymis <- eusilc$ypos
eusilc$ymis[sample(n , 700)] <- NA

# age groups used by the subgroup decompositions
eusilc$agegr <- factor(eusilc$age >= 40 , labels = c("under40" , "from40"))

# domains that cross the strata
eusilc$sizegr <- cut(eusilc$hsize , c(0 , 2 , 4 , Inf) , labels = c("small" , "medium" , "large"))

# bootstrap factors made by hand (n - 1 units drawn with replacement in each
# stratum), so that they do not depend on the version of the survey package
n.rep <- 10
boot.fac <- matrix(0 , n , n.rep)
for (idx in split(seq_len(n) , eusilc$db040)) {
  nh <- length(idx)
  for (b in seq_len(n.rep))
    boot.fac[idx , b] <-
      tabulate(sample.int(nh , nh - 1 , replace = TRUE) , nh) * nh / (nh - 1)
}

# fixed vectors that summarise the linearized variables
proj <- matrix(rnorm(n * 8) , n , 8)
some.rows <- sort(sample(n , 25))

### designs -------------------------------------------------------------------

make_design <- function(type) {
  lin <-
    svydesign(ids = ~ rb030 , strata = ~ db040 , weights = ~ rb050 , data = eusilc)
  rep_design <- function(repw , combined)
    svrepdesign(
      data = eusilc ,
      weights = ~ rb050 ,
      repweights = repw ,
      type = "bootstrap" ,
      combined.weights = combined
    )
  pop <-
    data.frame(rb090 = levels(eusilc$rb090) , Freq = c(4.1e6 , 4.3e6))
  des <- switch(
    type ,
    lin = lin ,
    lin.ps = postStratify(lin , ~ rb090 , pop) ,
    rep = {
      d <- rep_design(boot.fac , FALSE)
      d$repweights <- compressWeights(d$repweights)
      d
    } ,
    rep.uncompressed = rep_design(boot.fac , FALSE) ,
    rep.combined = rep_design(boot.fac * eusilc$rb050 , TRUE) ,
    db = {
      db.file <- tempfile(fileext = ".db")
      con <- DBI::dbConnect(RSQLite::SQLite() , db.file)
      DBI::dbWriteTable(con , "eusilc" , eusilc)
      DBI::dbDisconnect(con)
      svydesign(
        ids = ~ rb030 ,
        strata = ~ db040 ,
        weights = ~ rb050 ,
        data = "eusilc" ,
        dbname = db.file ,
        dbtype = "SQLite"
      )
    }
  )
  convey_prep(des)
}

design.types <-
  c("lin" , "lin.ps" , "rep" , "rep.uncompressed" , "rep.combined" , "db")

### calls ---------------------------------------------------------------------

calls <- list()
add <- function(name , fun , formula , ...)
  calls[[name]] <<- list(fun = fun , formula = formula , args = list(...))

for (v in c("eqincome" , "ymis")) {
  f <- as.formula(paste("~" , v))
  p <- if (v == "eqincome") ~ ypos else f
  m <- v == "ymis"
  s <- if (m) ".na" else ""
  nm <- function(x) paste0(x , s)

  add(nm("arpt") , "svyarpt" , f , na.rm = m)
  add(nm("arpr") , "svyarpr" , f , na.rm = m)
  add(nm("poormed") , "svypoormed" , f , na.rm = m)
  add(nm("rmpg") , "svyrmpg" , f , na.rm = m)
  add(nm("rmir") , "svyrmir" , f , age = ~ age , agelim = 65 , na.rm = m)
  add(nm("gpg") , "svygpg" , f , sex = ~ rb090 , na.rm = m)
  add(nm("qsr") , "svyqsr" , f , na.rm = m)
  add(nm("iqalpha") , "svyiqalpha" , f , alpha = .3 , na.rm = m)
  add(nm("isq") , "svyisq" , f , alpha = .3 , na.rm = m)
  add(nm("isq.upper") , "svyisq" , f , alpha = .8 , upper = TRUE , na.rm = m)
  add(nm("gini") , "svygini" , f , na.rm = m)
  add(nm("zenga") , "svyzenga" , p , na.rm = m)
  add(nm("lorenz") , "svylorenz" , f , quantiles = seq(0 , 1 , .25) , plot = FALSE , na.rm = m)
  for (e in c(.5 , 1))
    add(nm(paste0("atk" , e)) , "svyatk" , p , epsilon = e , na.rm = m)
  for (e in c(0 , 1 , 2)) {
    add(nm(paste0("gei" , e)) , "svygei" , p , epsilon = e , na.rm = m)
    add(nm(paste0("geidec" , e)) , "svygeidec" , p , subgroup = ~ agegr , epsilon = e , na.rm = m)
  }
  add(nm("jdiv") , "svyjdiv" , p , na.rm = m)
  add(nm("jdivdec") , "svyjdivdec" , p , subgroup = ~ agegr , na.rm = m)

  for (th in c("abs" , "relq" , "relm")) {
    a <- if (th == "abs") 10000 else NULL
    ar <- if (th == "abs") 30000 else NULL
    for (g in c(0 , 1 , 2))
      add(nm(paste("fgt" , g , th , sep = ".")) , "svyfgt" , f , g = g ,
          type_thresh = th , abs_thresh = a , thresh = TRUE , na.rm = m)
    add(nm(paste("fgtdec.2" , th , sep = ".")) , "svyfgtdec" , f , g = 2 ,
        type_thresh = th , abs_thresh = a , thresh = TRUE , na.rm = m)
    add(nm(paste("watts" , th , sep = ".")) , "svywatts" , p ,
        type_thresh = th , abs_thresh = a , thresh = TRUE , na.rm = m)
    add(nm(paste("wattsdec" , th , sep = ".")) , "svywattsdec" , p ,
        type_thresh = th , abs_thresh = a , thresh = TRUE , na.rm = m)
    for (type in c("Cha" , "FGTT1" , "FGTT2"))
      add(nm(paste("rich" , type , th , sep = ".")) , "svyrich" , f , type_measure = type ,
          g = c(Cha = 1 , FGTT1 = .5 , FGTT2 = 2)[[type]] , type_thresh = th ,
          abs_thresh = ar , thresh = TRUE , na.rm = m ,
          # the only rule until version 1.2.1. the default is another one since then
          bandwidth = if (utils::packageVersion("convey") > "1.2.1") "N")
  }
}

# linearized variable on the rows of the full sample, zero for missing rows
summarise_linearized <- function(z , rows) {
  if (is.null(z)) return(NULL)
  z <- as.matrix(z)
  id <- suppressWarnings(as.integer(rownames(z)))
  if (length(id) != nrow(z) || anyNA(id))
    id <- if (nrow(z) == n) seq_len(n) else if (nrow(z) == length(rows)) rows else NULL
  if (is.null(id)) return(list(length = nrow(z)))
  full <- matrix(0 , n , ncol(z))
  full[id ,] <- z
  list(
    length = nrow(z) ,
    sum = colSums(full) ,
    sumsq = colSums(full ^ 2) ,
    proj = crossprod(proj , full) ,
    rows = full[some.rows , , drop = FALSE]
  )
}

plain <- function(x) {
  x <- unclass(x)
  attributes(x) <- attributes(x)[intersect(names(attributes(x)) , c("names" , "dim" , "dimnames"))]
  x
}

attempt <- function(expr)
  tryCatch(suppressWarnings(expr) , error = function(e) list(error = conditionMessage(e)))

run_estimate <- function(cl , des , rows)
  attempt({
    a <- Filter(Negate(is.null) , cl$args)
    # these two do not have design effects in version 1.0.1
    a <- c(a , list(deff = !(cl$fun %in% c("svyfgtdec" , "svywattsdec")) , linearized = TRUE))
    r <- do.call(cl$fun , c(list(cl$formula , des) , a))
    x <- if (is.list(r)) r[[1]] else r
    lin <- attr(r , "linearized")
    if (is.null(lin)) lin <- attr(x , "linearized")
    if (is.null(lin)) lin <- attr(r , "lin")
    if (is.null(lin)) lin <- attr(x , "lin")
    list(
      coef = plain(coef(r)) ,
      vcov = plain(vcov(r)) ,
      deff = if (!is.null(attr(r , "deff"))) plain(attr(r , "deff")) ,
      thresh = if (!is.null(attr(r , "thresh"))) plain(attr(r , "thresh")) ,
      linearized = summarise_linearized(lin , rows)
    )
  })

run_by <- function(cl , des , covmat)
  attempt({
    a <- Filter(Negate(is.null) , cl$args)
    r <- do.call(svyby , c(list(cl$formula , ~ sizegr , des , get(cl$fun) , covmat = covmat) , a))
    list(coef = plain(coef(r)) , se = unname(as.matrix(SE(r))) ,
         vcov = if (covmat) unname(plain(vcov(r))))
  })

run_call <- function(type , name) {
  cl <- calls[[name]]
  des <- designs[[type]]
  if (type == "db") des <- open(des)
  on.exit(if (type == "db") close(des))
  # this subset leaves out whole strata
  in.dom <- eusilc$db040 %in% c("Tyrol" , "Vienna")
  list(
    full = run_estimate(cl , des , seq_len(n)) ,
    domain = run_estimate(cl , subset(des , db040 %in% c("Tyrol" , "Vienna")) , which(in.dom)) ,
    by = run_by(cl , des , FALSE)
  )
}

