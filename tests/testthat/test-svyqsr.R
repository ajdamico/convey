skip_on_cran()

for (keep in list(NULL , quote(eqincome > 0)))
  check_measure(
    svyqsr ,
    keep = keep ,
    tolerance = list(cv = 0.2 , se = 0.05 , se.by = 0.1 , cv.domain = 0.05)
  )

test_that("svyqsr works on unweighted designs" , expect_unweighted(svyqsr))

test_that("svyqsr matches vardpoor" , {
  skip_if_not_installed("vardpoor")
  v <- vardpoor_results(vardpoor::linqsr)
  a <- svyqsr(~ eqincome , linearized_design())
  b <- svyby(~ eqincome , ~ hsize , linearized_design() , svyqsr)
  expect_equal(as.numeric(coef(a)) , v$coef)
  expect_equal(as.numeric(SE(a)) , v$se)
  expect_equal(as.numeric(coef(b)) , v$coef.by)
  expect_equal(as.numeric(SE(b)) , v$se.by)
})

test_that("other groups of svyqsr, by hand" , {
  x <- small_data()
  y <- x$y
  w <- x$rb050
  N <- sum(w)
  h <- sqrt(sum(w * (y - sum(w * y) / N) ^ 2) / N) * N ^ -0.2
  # total up to a quantile, and its linearized variable
  lower <- function(p) {
    o <- order(y)
    q <- y[o][which(cumsum(w[o]) / N >= p)[1]]
    kernel <- w * dnorm((q - y) / h) / h
    list(value = sum((w * y)[y <= q]) , lin = y * (y <= q) - sum(y * kernel) * ((y <= q) - p) / sum(kernel))
  }
  for (orders in list(c(0.1 , 0.9) , c(0.2 , 0.6) , c(0.4 , 0.9) , c(0.5 , 0.5))) {
    bottom <- lower(orders[1])
    top <- lower(orders[2])
    ratio <- (sum(w * y) - top$value) / bottom$value
    lin <- (y - top$lin - ratio * bottom$lin) / bottom$value
    for (k in c("linearized" , "replicates")) {
      a <- svyqsr(~ y , small_prepared()[[k]] , alpha1 = orders[1] , alpha2 = orders[2] , linearized = TRUE)
      expect_equal(as.numeric(coef(a)) , ratio , info = k)
      expect_same_scale(as.numeric(attr(a , "linearized")) , lin , info = paste(k , orders[1] , orders[2]))
    }
  }
  # alpha2 is 1 - alpha1 if it is not given
  expect_same_estimates(svyqsr(~ y , small_prepared()$linearized , 0.1) , svyqsr(~ y , small_prepared()$linearized , 0.1 , 0.9))
})
