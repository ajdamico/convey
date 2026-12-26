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
