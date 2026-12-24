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
