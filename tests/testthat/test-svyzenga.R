skip_on_cran()

for (estimator in c("barabesi" , "langel"))
  check_measure(
    svyzenga ,
    args = list(estimator = estimator) ,
    keep = quote(eqincome > 0) ,
    tolerance = list(cv = 0.2 , se.by = 0.2 , cv.domain = 0.05)
  )

test_that("svyzenga works on unweighted designs" , {
  expect_unweighted(svyzenga)
  expect_unweighted(svyzenga , estimator = "langel")
})

# estimators of the zenga index: Barabesi, Diana and Perri (2016), the default, and
# Langel and Tille (2012)
test_that("the default is the estimator of barabesi and others" , {
  for (d in small_ready()) {
    a <- svyzenga(~ y1 , d)
    b <- svyzenga(~ y1 , d , estimator = "barabesi")
    expect_identical(coef(a) , coef(b))
    expect_identical(vcov(a) , vcov(b))
    expect_false(isTRUE(all.equal(coef(a) , coef(svyzenga(~ y1 , d , estimator = "langel")))))
    expect_error(svyzenga(~ y1 , d , estimator = "other") , "langel")
  }
})

test_that("the estimator of langel and tille is the integral of the zenga curve" , {
  x <- small_sample()
  zeros <- ifelse(x$age %in% 30:35 , 0 , x$y1)
  for (y in list(x$y1 , x$y2 , zeros)) {
    o <- order(y)
    w <- x$rb050[o]
    p <- (seq_len(1e5) - 0.5) / 1e5
    share <- approx(c(0 , cumsum(w) / sum(w)) , c(0 , cumsum(w * y[o]) / sum(w * y[o])) , p)$y
    expect_equal(CalcZenga(y , x$rb050 , "langel") , mean(1 - share / p * (1 - p) / (1 - share)) , tolerance = 1e-8)
  }
})

test_that("it matches the index published in table 1 of langel and tille" , {
  data("eusilc" , package = "laeken" , envir = environment())
  y <- eusilc$eqIncome[eusilc$eqIncome > 0]
  expect_length(y , 14824)
  expect_equal(round(CalcZenga(y , rep(1 , length(y)) , "langel") , 4) , 0.5872)
})

test_that("its linearized variable is the derivative of the estimate" , {
  x <- small_sample()
  w <- x$rb050
  zeros <- ifelse(x$age %in% 30:35 , 0 , x$y1)
  for (y in list(x$y1 , x$y2 , zeros)) {
    z <- CalcZenga_IF(y , w , "langel")
    expect_equal(sum(w * z) , 0)
    # the poorest, the richest, and some people between them
    for (i in order(y)[c(1 , 2 , 300 , 900 , 1499 , 1500)]) {
      up <- down <- w
      up[i] <- w[i] * (1 + 1e-4)
      down[i] <- w[i] * (1 - 1e-4)
      slope <- (CalcZenga(y , up , "langel") - CalcZenga(y , down , "langel")) / (2e-4 * w[i])
      expect_lt(abs(slope - z[i]) / sd(z) , 1e-4)
    }
  }
})

test_that("tied incomes do not depend on the order of the rows" , {
  x <- small_sample()
  y <- round(x$y1 , -3)
  w <- x$rb050
  z <- CalcZenga_IF(y , w , "langel")
  set.seed(6)
  o <- sample(length(y))
  expect_equal(CalcZenga(y[o] , w[o] , "langel") , CalcZenga(y , w , "langel") , tolerance = 1e-12)
  expect_equal(CalcZenga_IF(y[o] , w[o] , "langel") , z[o] , tolerance = 1e-8)
  # one person with the weight of the group gives the same
  groups <- rowsum(w , y)
  expect_equal(CalcZenga(as.numeric(rownames(groups)) , groups[, 1] , "langel") , CalcZenga(y , w , "langel") , tolerance = 1e-12)
})

test_that("special cases" , {
  expect_equal(CalcZenga(rep(5 , 100) , 1:100 , "langel") , 0)
  expect_equal(CalcZenga_IF(rep(5 , 100) , 1:100 , "langel") , rep(0 , 100))
  expect_equal(CalcZenga(3 , 2 , "langel") , 0)
  # rows with zero weight do not count
  expect_equal(CalcZenga(c(NA , 1 , 2 , 9) , c(0 , 1 , 2 , 1) , "langel") , CalcZenga(c(1 , 2 , 9) , c(1 , 2 , 1) , "langel"))
  expect_equal(CalcZenga_IF(c(NA , 1 , 2 , 9) , c(0 , 1 , 2 , 1) , "langel")[1] , 0)
  expect_error(svyzenga(~ y1 , update(small_ready()$linearized , y1 = -y1) , estimator = "langel") , "non-negative")
})

test_that("domains, svyby() and replicates" , {
  for (d in small_ready()) {
    a <- svyby(~ y1 , ~ ag , d , svyzenga , estimator = "langel" , covmat = TRUE)
    b <- svyzenga(~ y1 , subset(d , ag == "old") , estimator = "langel")
    expect_equal(coef(a)[["old"]] , coef(b)[[1]])
    expect_equal(as.numeric(SE(a))[2] , as.numeric(SE(b)))
    expect_equal(dim(vcov(a)) , c(2 , 2))
  }
  # each replicate, by hand
  d <- small_ready()$replicates
  qq <- svyzenga(~ y1 , d , estimator = "langel" , return.replicates = TRUE)$replicates
  rw <- weights(d , "analysis")
  expect_equal(as.numeric(qq[c(1 , 30)]) , c(CalcZenga(small_sample()$y1 , rw[, 1] , "langel") , CalcZenga(small_sample()$y1 , rw[, 30] , "langel")))
})
