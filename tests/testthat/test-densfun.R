skip_on_cran()

x <- with_seed(1 , data.frame(Y = rchisq(10 , 3) , H = "str1" , PSU = 1:10 , w = 2))
design <- convey_prep(svydesign(id = ~ PSU , strata = ~ H , weights = ~ w , data = x))

test_that("densfun returns a density" , {
  a <- densfun(~ Y , design , x = 3 , fun = "F")
  expect_lte(a , 1)
  expect_gte(a , 0)
  # gaussian kernel
  N <- sum(x$w)
  h <- sqrt(sum(x$w * (x$Y - weighted.mean(x$Y , x$w)) ^ 2) / N) / N ^ 0.2
  expect_equal(as.numeric(a) , sum(x$w * dnorm((3 - x$Y) / h)) / (N * h))
})

test_that("densfun: missing values, bandwidth and errors" , {
  y <- c(NA , x$Y[-1])
  d <- update(design , Y2 = y)
  expect_true(is.na(densfun(~ Y2 , d , x = 3)))
  expect_equal(densfun(~ Y2 , d , x = 3 , na.rm = TRUE) , densfun(~ Y2 , subset(d , !is.na(Y2)) , x = 3))
  expect_equal(as.numeric(densfun(~ Y , design , x = 3 , h = 2)) , mean(dnorm((3 - x$Y) / 2)) / 2)
  # the density of the total of the incomes
  expect_equal(as.numeric(densfun(~ Y , design , x = 3 , h = 2 , FUN = "big_s")) , sum(x$w * x$Y * dnorm((3 - x$Y) / 2)) / 2)
  expect_error(densfun(~ Y , design , x = 3 , FUN = "f") , "valid choices")
})

test_that("arguments of densfun" , {
  expect_error(densfun(~ Y , design , x = c(1 , 3)) , "x= must be one number")
  expect_error(densfun(~ Y + w , design , x = 3) , "only one variable")
  for (h in list(-5 , 0 , c(1 , 2) , "other")) expect_error(densfun(~ Y , design , x = 3 , h = h) , "h= must be")
  expect_equal(densfun(~ Y , design , x = 3 , h = "N") , densfun(~ Y , design , x = 3))
})
