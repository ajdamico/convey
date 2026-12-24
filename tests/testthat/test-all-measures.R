skip_on_cran()

test_that("linearized and replicate designs are close, for every measure" , {
  f <- measures(abs = 10000 , rich.abs = 10000)
  f$fgt0.abs <- function(formula , design , ...) svyfgt(formula , design , g = 0 , abs_thresh = 10000 , ...)
  f$rmir <- function(formula , design , ...) svyrmir(formula , design , age = ~ age , med_old = TRUE , ...)
  f$iqalpha <- function(formula , design , ...) svyiqalpha(formula , design , alpha = 0.5 , ...)
  f$isq <- function(formula , design , ...) svyisq(formula , design , alpha = 0.2 , ...)
  f$gei <- function(formula , design , ...) svygei(formula , design , epsilon = 0.5 , ...)
  f$geidec <- function(formula , design , ...) svygeidec(formula , ~ rb090 , design , epsilon = 0.5 , ...)
  f$jdivdec <- function(formula , design , ...) svyjdivdec(formula , ~ rb090 , design , ...)
  f$lorenz <- function(formula , design , ...)
    svylorenz(formula , design , quantiles = seq(0 , 1 , 0.05) , alpha = 0.01 , plot = FALSE , ...)
  f$atk <- function(formula , design , ...) svyatk(formula , design , ...)

  linearized <- subset(linearized_design() , eqincome > 0)
  replicates <- subset(replicate_design() , eqincome > 0)
  for (name in names(f)) {
    a <- f[[name]](~ eqincome , linearized)
    b <- f[[name]](~ eqincome , replicates)
    expect_equal(coef(a) , coef(b) , info = name)
    difference <- abs(as.numeric(SE(a)) - as.numeric(SE(b)))
    # components that are zero, such as the curve at 0, have no error
    size <- ifelse(coef(a) == 0 , 1 , abs(coef(a)))
    limit <- if (name == "gpg") NA else 0.05
    if (!is.na(limit)) expect_true(all(difference / size < limit) , info = name)
    expect_true(all(difference / max(size) < 0.05) , info = name)
  }
})
