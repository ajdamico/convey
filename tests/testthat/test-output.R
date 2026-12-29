skip_on_cran()

both <- function() small_prepared()[c("linearized" , "replicates")]

test_that("print() shows the estimates, the standard errors and the design effects" , {
  for (d in both()) {
    for (estimator in c("osier" , "eurostat")) {
      a <- svygini(~ y , d , estimator = estimator)
      expect_output(print(a) , "gini +SE")
      expect_output(print(a) , format(signif(coef(a)[[1]] , 4)) , fixed = TRUE)
      expect_output(print(svygini(~ y , d , estimator = estimator , deff = TRUE)) , "gini +SE +DEff")
    }
    expect_output(print(svygeidec(~ y , d , subgroup = ~ ag)) , "total .*within .*between")
    expect_output(print(svyfgtdec(~ y , d , g = 2 , abs_thresh = 12000)) , "fgt2 .*fgt0 .*fgt1")
  }
  for (estimator in c("osier" , "eurostat"))
    expect_output(print(svygini(~ y , both()$replicates , estimator = estimator , return.replicates = TRUE)) , "gini +SE")
})

test_that("the thresholds are returned" , {
  for (d in both()) {
    s <- subset(d , age < 60)
    line <- 0.6 * as.numeric(coef(svyiqalpha(~ y , d , alpha = 0.5)))
    mean <- as.numeric(coef(svymean(~ y , d)))
    for (relative in c("relq" , "relm")) {
      z <- if (relative == "relq") line else 0.6 * mean
      calls <-
        list(
          svyfgt(~ y , s , g = 1 , type_thresh = relative , thresh = TRUE) ,
          svyfgtdec(~ y , s , g = 2 , type_thresh = relative , thresh = TRUE) ,
          svywatts(~ y , s , type_thresh = relative , thresh = TRUE) ,
          svywattsdec(~ y , s , type_thresh = relative , thresh = TRUE) ,
          svyrich(~ y , s , type_measure = "Cha" , g = 1 , percent = 0.6 , type_thresh = relative , thresh = TRUE)
        )
      for (a in calls) expect_equal(as.numeric(attr(a , "thresh")) , z)
    }
    expect_equal(as.numeric(attr(svyfgt(~ y , s , g = 1 , abs_thresh = 9000 , thresh = TRUE) , "thresh")) , 9000)
    a <- svyrmpg(~ y , s , thresh = TRUE , poor_median = TRUE)
    expect_equal(as.numeric(attr(a , "thresh")) , line)
    expect_equal(as.numeric(attr(a , "poor_median")) , as.numeric(coef(svypoormed(~ y , s))))
    expect_equal(as.numeric(coef(a)) , 1 - as.numeric(attr(a , "poor_median")) / line)
  }
})

test_that("the parts of the ratios are returned" , {
  for (d in both()) {
    a <- svyqsr(~ y , d , upper_quant = TRUE , lower_quant = TRUE , upper_tot = TRUE , lower_tot = TRUE)
    expect_equal(as.numeric(coef(a)) , as.numeric(attr(a , "upper_tot") / attr(a , "lower_tot")))
    expect_equal(as.numeric(attr(a , "lower_quant")) , as.numeric(coef(svyiqalpha(~ y , d , alpha = 0.2))))
    expect_equal(as.numeric(attr(a , "upper_quant")) , as.numeric(coef(svyiqalpha(~ y , d , alpha = 0.8))))
    expect_equal(as.numeric(attr(a , "lower_tot")) , as.numeric(coef(svyisq(~ y , d , alpha = 0.2))))

    a <- svyrmir(~ y , d , age = ~ age , agelim = 50 , med_old = TRUE , med_young = TRUE)
    expect_equal(as.numeric(coef(a)) , as.numeric(attr(a , "med_old") / attr(a , "med_young")))
  }
})

test_that("svyisq adds the incomes below or above a quantile" , {
  x <- small_data()
  for (d in both()) {
    q <- as.numeric(coef(svyiqalpha(~ y , d , alpha = 0.7)))
    lower <- svyisq(~ y , d , alpha = 0.7)
    upper <- svyisq(~ y , d , alpha = 0.7 , upper = TRUE)
    expect_equal(as.numeric(coef(lower)) , sum((x$y * x$rb050)[x$y <= q]))
    expect_equal(as.numeric(coef(upper)) , sum((x$y * x$rb050)[x$y > q]))
  }
})

test_that("the lorenz curve is drawn" , {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  for (d in both()) {
    a <- svylorenz(~ y , d , quantiles = seq(0 , 1 , 0.25))
    b <- svylorenz(~ y , d , quantiles = seq(0 , 1 , 0.25) , plot = FALSE)
    expect_same_estimates(a , b)
    expect_silent(svylorenz(~ y , d , quantiles = seq(0 , 1 , 0.25) , empirical = TRUE , curve.col = "red"))
    expect_error(svylorenz(~ y , d , col = "red") , "curve.col")
  }
})

test_that("coef() returns only the estimates and their names" , {
  m <- c(measures() , list(thresh = function(formula , design , ...) svyfgt(formula , design , g = 1 , type_thresh = "relq" , thresh = TRUE)))
  for (kind in c("linearized" , "replicates")) for (name in names(m)) {
    a <- coef(m[[name]](~ y , small_prepared()[[kind]]))
    expect_named(attributes(a) , "names" , info = paste(kind , name))
  }
})

test_that("the class of the results says the kind of design" , {
  m <- measures()
  for (name in names(m)) {
    expect_s3_class(a <- m[[name]](~ y , small_prepared()$linearized) , "svystat")
    expect_false(inherits(a , "svrepstat") , info = name)
    expect_s3_class(m[[name]](~ y , small_prepared()$replicates) , "svrepstat")
  }
})
