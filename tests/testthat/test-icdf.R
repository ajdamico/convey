skip_on_cran()

x <- with_seed(1 , data.frame(Y = rchisq(10 , 3) , H = "str1" , PSU = 1:10 , w = 2))
design <- convey_prep(svydesign(id = ~ PSU , strata = ~ H , weights = ~ w , data = x))

test_that("icdf returns a proportion and its linearized variable" , {
  a <- icdf(~ Y , design , 5)
  expect_s3_class(a , "cvystat")
  expect_length(a , 1)
  expect_true(is.numeric(a[1]))
  expect_length(attr(a , "lin") , nrow(x))
  expect_named(attributes(a) , c("class" , "lin" , "var" , "statistic"))
  expect_equal(a[[1]] , mean(x$Y <= 5))
})

test_that("icdf is the mean of an indicator" , {
  d <- update(design , Y2 = c(NA , x$Y[-1]) , below = 1 * (Y2 <= 5))
  expect_true(is.na(coef(icdf(~ Y2 , d , 5))))
  a <- icdf(~ Y2 , d , 5 , na.rm = TRUE)
  b <- svymean(~ below , subset(d , !is.na(Y2)))
  expect_equal(c(coef(a) , SE(a)) , unname(c(coef(b) , SE(b))))
})

test_that("icdf counts the people with an income equal to x" , {
  d <- update(design , r = rep(c(1 , 2 , 3) , c(3 , 4 , 3)))
  expect_equal(as.numeric(coef(icdf(~ r , d , 2))) , 0.7)
})

test_that("icdf in replicate-weighted designs" , {
  for (d in small_prepared()["replicates"]) for (mse in c(FALSE , TRUE)) {
    d$mse <- mse
    for (s in list(d , subset(d , age < 60))) {
      a <- icdf(~ y , s , 15000)
      expect_same_estimates(a , svymean(~ below , update(s , below = 1 * (y <= 15000))))
      expect_s3_class(a , "svrepstat")
      expect_length(attr(a , "lin") , nrow(d$variables))
    }
    expect_output(print(a) , "cdf")
  }
})

test_that("arguments of icdf" , {
  expect_error(icdf(~ Y , design , c(1 , 2)) , "x= must be one number")
  expect_error(icdf(~ Y + w , design , 1) , "only one variable")
})

test_that("icdf and densfun in databases" , {
  skip_if_not_installed("RSQLite")
  with_database("eusilc" , function(linearized , replicates) {
    # a variable of the session with the name of the one of the design
    eqincome <- rep(1 , nrow(eusilc_data()))
    for (k in 1:2) {
      d <- list(linearized , replicates)[[k]]
      m <- list(linearized_design() , replicate_design())[[k]]
      expect_same_estimates(icdf(~ eqincome , d , 15000) , icdf(~ eqincome , m , 15000))
      expect_same_estimates(icdf(~ eqincome , subset(d , age < 30) , 15000) , icdf(~ eqincome , subset(m , age < 30) , 15000))
      expect_equal(densfun(~ eqincome , d , 15000) , densfun(~ eqincome , m , 15000))
    }
  })
})
