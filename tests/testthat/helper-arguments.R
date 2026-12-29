# designs shared by the tests of the arguments added in version 1.3.0. the incomes are
# rounded, so that many people have the same income and some are exactly at a threshold.
small_sample <- local({
  x <- NULL
  function() {
    if (is.null(x)) {
      e <- new.env()
      data("eusilc" , package = "laeken" , envir = e)
      y <- e$eusilc
      names(y) <- tolower(names(y))
      set.seed(3)
      y <- y[sample(nrow(y) , 1500) , ]
      y$y1 <- round(y$eqincome , -2) + 100
      y$y2 <- y$y1 * exp(rnorm(nrow(y) , 0 , 0.2))
      y$ag <- cut(y$age , c(-2 , 40 , 100) , labels = c("young" , "old"))
      row.names(y) <- NULL
      x <<- y
    }
    x
  }
})

# a linearized and a replicate-weighted design, not prepared with convey_prep
small_raw <- local({
  d <- NULL
  function() {
    if (is.null(d)) {
      lin <- survey::svydesign(ids = ~ rb030 , strata = ~ db040 , weights = ~ rb050 , data = small_sample())
      set.seed(4)
      d <<- list(linearized = lin , replicates = survey::as.svrepdesign(lin , type = "bootstrap" , replicates = 30))
    }
    d
  }
})

small_ready <- function() lapply(small_raw() , convey_prep)

# the same functions, without the warnings of the experimental ones, unless quiet = FALSE
# (see test-experimental.R)
hide_experimental <- function(functions , quiet) {
  if (!quiet) return(functions)
  lapply(functions , function(f) function(...) suppressWarnings(f(...) , classes = "convey_experimental"))
}

# one call for each measure with one estimate for each variable, which accept several variables
one_number <- function(quiet = TRUE)
  hide_experimental(list(
    arpt = function(f , d , ...) svyarpt(f , d , ...) ,
    arpr = function(f , d , ...) svyarpr(f , d , ...) ,
    poormed = function(f , d , ...) svypoormed(f , d , ...) ,
    rmpg = function(f , d , ...) svyrmpg(f , d , ...) ,
    fgt.relq = function(f , d , ...) svyfgt(f , d , g = 1 , type_thresh = "relq" , ...) ,
    fgt.relm = function(f , d , ...) svyfgt(f , d , g = 0 , type_thresh = "relm" , ...) ,
    watts.relq = function(f , d , ...) svywatts(f , d , type_thresh = "relq" , ...) ,
    rich.relq = function(f , d , ...) svyrich(f , d , type_measure = "Cha" , g = 1 , type_thresh = "relq" , ...) ,
    fgt.abs = function(f , d , ...) svyfgt(f , d , g = 1 , abs_thresh = 11000 , ...) ,
    watts.abs = function(f , d , ...) svywatts(f , d , abs_thresh = 11000 , ...) ,
    rich.abs = function(f , d , ...) svyrich(f , d , type_measure = "FGTT1" , g = 1 , abs_thresh = 25000 , ...) ,
    rmir = function(f , d , ...) svyrmir(f , d , age = ~ age , agelim = 50 , ...) ,
    gpg = function(f , d , ...) svygpg(f , d , sex = ~ rb090 , ...) ,
    iqalpha = function(f , d , ...) svyiqalpha(f , d , alpha = 0.3 , ...) ,
    isq = function(f , d , ...) svyisq(f , d , alpha = 0.3 , ...) ,
    qsr = function(f , d , ...) svyqsr(f , d , ...) ,
    gini = function(f , d , ...) svygini(f , d , ...) ,
    gini.eurostat = function(f , d , ...) svygini(f , d , estimator = "eurostat" , ...) ,
    zenga = function(f , d , ...) svyzenga(f , d , ...) ,
    zenga.langel = function(f , d , ...) svyzenga(f , d , estimator = "langel" , ...) ,
    atk = function(f , d , ...) svyatk(f , d , epsilon = 0.5 , ...) ,
    gei = function(f , d , ...) svygei(f , d , epsilon = 1 , ...) ,
    jdiv = function(f , d , ...) svyjdiv(f , d , ...)
  ) , quiet)

# and for the ones with several estimates for each variable: the decompositions, which accept only
# one variable, and the lorenz curve
decompositions <- function(quiet = TRUE)
  hide_experimental(list(
    fgtdec.relq = function(f , d , ...) svyfgtdec(f , d , g = 2 , type_thresh = "relq" , ...) ,
    wattsdec.relq = function(f , d , ...) svywattsdec(f , d , type_thresh = "relq" , ...) ,
    fgtdec.abs = function(f , d , ...) svyfgtdec(f , d , g = 2 , abs_thresh = 11000 , ...) ,
    wattsdec.abs = function(f , d , ...) svywattsdec(f , d , abs_thresh = 11000 , ...) ,
    geidec = function(f , d , ...) svygeidec(f , ~ ag , d , epsilon = 1 , ...) ,
    jdivdec = function(f , d , ...) svyjdivdec(f , ~ ag , d , ...) ,
    lorenz = function(f , d , ...) svylorenz(f , d , quantiles = c(0.2 , 0.5) , plot = FALSE , ...)
  ) , quiet)

# measures with a threshold estimated from the full sample
relative <- function(name) name %in% c("arpt" , "arpr" , "poormed" , "rmpg") | grepl("rel[qm]$" , name)
