# bandwidth of the densities
skip_on_cran()

uses.density <- c("arpt" , "arpr" , "poormed" , "rmpg" , "fgt.relq" , "fgt.relm" , "rmir" , "iqalpha" , "isq" , "qsr" , "watts.relq" , "rich.relq")

test_that("the rules" , {
  x <- small_sample()
  w <- x$rb050
  N <- sum(w)
  sigma <- sqrt(sum(w * (x$y1 - weighted.mean(x$y1 , w)) ^ 2) / N)
  expect_equal(h_fun(x$y1 , w) , sigma * N ^ -0.2)
  expect_equal(h_fun(x$y1 , w , "n") , sigma * nrow(x) ^ -0.2)
  # rows with zero weight do not count
  expect_equal(h_fun(c(x$y1 , 1) , c(w , 0) , "n") , sigma * nrow(x) ^ -0.2)
  expect_error(h_fun(x$y1 , w , "other") , 'must be "N", "n" or "robust"')
})

test_that("the robust rule is the one of silverman" , {
  x <- small_sample()
  w <- x$rb050
  sigma <- sqrt(sum(w * (x$y1 - weighted.mean(x$y1 , w)) ^ 2) / sum(w))
  o <- order(x$y1)
  cdf <- cumsum(w[o]) / sum(w)
  iqr <- x$y1[o][which(cdf >= 0.75)[1]] - x$y1[o][which(cdf >= 0.25)[1]]
  expect_lt(iqr / 1.34 , sigma)
  expect_equal(h_fun(x$y1 , w , "robust") , 0.9 * iqr / 1.34 * nrow(x) ^ -0.2)
  # with equal weights it is close to stats::bw.nrd0, which defines sd and quartiles in another way
  expect_equal(h_fun(x$y1 , rep(1 , nrow(x)) , "robust") , bw.nrd0(x$y1) , tolerance = 0.01)
  # it uses the standard deviation if it is smaller, or if the interquartile range is zero
  y <- rep(c(0 , 10) , 50)
  expect_equal(h_fun(y , rep(2 , 100) , "robust") , 0.9 * 5 * 100 ^ -0.2)
  y <- c(rep(5 , 90) , 1:10)
  expect_equal(h_fun(y , rep(1 , 100) , "robust") , 0.9 * sqrt(mean((y - mean(y)) ^ 2)) * 100 ^ -0.2)
  # one very large income changes the other rules, but almost not this one
  y <- x$y1
  y[which.max(y)] <- 1e9
  expect_equal(h_fun(y , w , "robust") , h_fun(x$y1 , w , "robust"))
  expect_gt(h_fun(y , w , "n") / h_fun(x$y1 , w , "n") , 100)
  # rows with zero weight do not count, also if the income is missing
  expect_equal(h_fun(c(NA , x$y1) , c(0 , w) , "robust") , h_fun(x$y1 , w , "robust"))
})

test_that("a rule and its value give the same standard errors" , {
  x <- small_sample()
  d <- small_ready()$linearized
  for (name in uses.density) {
    f <- one_number()[[name]]
    # the default of svyrich is the robust rule
    default <- if (name == "rich.relq") "robust" else "N"
    expect_equal(vcov(f(~ y1 , d)) , vcov(f(~ y1 , d , bandwidth = default)) , tolerance = 1e-14 , info = name)
    for (rule in c("N" , "robust" , "n")) {
      a <- f(~ y1 , d , bandwidth = rule)
      expect_equal(coef(a) , coef(f(~ y1 , d)) , info = name)
      expect_equal(vcov(a) , vcov(f(~ y1 , d , bandwidth = h_fun(x$y1 , x$rb050 , rule))) , tolerance = 1e-10 , info = name)
    }
    expect_false(isTRUE(all.equal(vcov(f(~ y1 , d)) , vcov(a) , tolerance = 1e-6)) , info = name)
  }
})

test_that("the standard error of a quantile, by hand" , {
  x <- small_sample()
  d <- small_ready()$linearized
  h <- 700
  q <- as.numeric(coef(svyiqalpha(~ y1 , d , alpha = 0.5)))
  density <- sum(x$rb050 * dnorm(q , x$y1 , h)) / sum(x$rb050)
  d <- update(d , below = 1 * (y1 <= q))
  expect_equal(
    as.numeric(SE(svyiqalpha(~ y1 , d , alpha = 0.5 , bandwidth = h))) ,
    as.numeric(SE(svymean(~ below , d))) / density ,
    tolerance = 1e-3
  )
})

test_that("the decompositions follow the measures" , {
  d <- small_ready()$linearized
  for (b in list("n" , "robust" , 500)) {
    a <- svyfgtdec(~ y1 , d , g = 2 , type_thresh = "relq" , bandwidth = b)
    expect_equal(sqrt(diag(vcov(a)))[[2]] , as.numeric(SE(svyfgt(~ y1 , d , g = 0 , type_thresh = "relq" , bandwidth = b))))
    a <- svywattsdec(~ y1 , d , type_thresh = "relq" , bandwidth = b)
    expect_equal(sqrt(diag(vcov(a)))[[1]] , as.numeric(SE(svywatts(~ y1 , d , type_thresh = "relq" , bandwidth = b))))
  }
})

test_that("replicate-weighted designs use it only in the linearized variable" , {
  d <- small_ready()$replicates
  for (name in uses.density) {
    f <- one_number()[[name]]
    a <- f(~ y1 , d , bandwidth = 500 , return.if = "linearized")
    expect_equal(vcov(a) , vcov(f(~ y1 , d)) , info = name)
    b <- f(~ y1 , small_ready()$linearized , bandwidth = 500 , return.if = "linearized")
    expect_equal(as.vector(attr(a , "linearized")) , as.vector(attr(b , "linearized")) , info = name)
  }
})

test_that("other values stop with an error" , {
  for (b in list("other" , 0 , -1 , NA , Inf , c(1 , 2)))
    expect_error(svyarpr(~ y1 , small_ready()$linearized , bandwidth = b) , "bandwidth= must be")
})

test_that("the bandwidth of only one income is zero, without a warning" , {
  # the sums differ by rounding with some of these numbers
  for (y in c(53.3 , 777.77 , 1000.1 , 12345.67)) for (w in c(1 , 3.3 , 510.25))
    for (rule in c("N" , "n" , "robust")) expect_no_warning(expect_lt(h_fun(rep(y , 3) , rep(w , 3) , rule) , 1e-6 * y))
})

test_that("the bandwidth of svyrich changes only the standard errors that depend on a density" , {
  d <- small_ready()$linearized
  cases <- expand.grid(type = c("abs" , "relq" , "relm") , g = c(0 , 1) , stringsAsFactors = FALSE)
  for (i in seq_len(nrow(cases))) {
    f <- function(...) svyrich(~ y1 , d , type_measure = "FGTT1" , g = cases$g[i] , type_thresh = cases$type[i] , abs_thresh = if (cases$type[i] == "abs") 25000 , ...)
    a <- f()
    b <- f(bandwidth = "N")
    expect_equal(coef(a) , coef(b))
    expect_equal(vcov(a) , vcov(f(bandwidth = "robust")))
    uses <- cases$type[i] == "relq" || (cases$type[i] == "relm" && cases$g[i] == 0)
    expect_equal(isTRUE(all.equal(vcov(a) , vcov(b) , tolerance = 1e-10)) , !uses , info = paste(cases[i , ] , collapse = " "))
  }
})

test_that("the headcount ratio of the rich is one minus the poverty rate at the same threshold, with the same bandwidth" , {
  d <- small_ready()$linearized
  for (type in c("relq" , "relm")) {
    a <- svyrich(~ y1 , d , type_measure = "FGTT1" , g = 0 , type_thresh = type , percent = 1.5 , bandwidth = "N")
    b <- svyfgt(~ y1 , d , g = 0 , type_thresh = type , percent = 1.5 , bandwidth = "N")
    expect_equal(coef(a)[[1]] , 1 - coef(b)[[1]])
    expect_equal(as.numeric(SE(a)) , as.numeric(SE(b)))
  }
})
