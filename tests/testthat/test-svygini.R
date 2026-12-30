skip_on_cran()

for (estimator in c("osier" , "eurostat")) for (keep in list(NULL , quote(eqincome > 0)))
  check_measure(
    svygini ,
    args = list(estimator = estimator) ,
    keep = keep ,
    compared = 7 ,
    tolerance = list(cv = 0.05 , cv.by = 0.1 , se.by = 0.2 , cv.domain = 0.05)
  )

test_that("svygini works on unweighted designs" , {
  expect_unweighted(svygini)
  expect_unweighted(svygini , estimator = "eurostat")
})

# vardpoor has only the estimator of Osier (2009), the default
test_that("svygini matches vardpoor" , {
  skip_if_not_installed("vardpoor")
  v <- vardpoor_results(vardpoor::lingini)
  a <- svygini(~ eqincome , linearized_design())
  b <- svyby(~ eqincome , ~ hsize , linearized_design() , svygini)
  expect_equal(100 * as.numeric(coef(a)) , v$coef)
  expect_equal(100 * as.numeric(SE(a)) , v$se)
  expect_equal(100 * as.numeric(coef(b)) , v$coef.by)
  expect_equal(100 * as.numeric(SE(b)) , v$se.by)
})

### the two estimators --------------------------------------------------------

# "eurostat" is the estimator of eurostat, which does not depend on the scale of the weights
by_laeken <- function(x) laeken::gini(x$eqincome , weights = x$rb050)$value / 100

test_that("estimator = 'eurostat' matches laeken" , {
  eusilc <- eusilc_data()
  des <- linearized_design()
  rep <- replicate_design()
  a <- svygini(~ eqincome , des , estimator = "eurostat")
  b <- svyby(~ eqincome , ~ hsize , des , svygini , estimator = "eurostat")
  r <- svygini(~ eqincome , rep , estimator = "eurostat" , return.replicates = TRUE)
  expect_equal(as.numeric(coef(a)) , by_laeken(eusilc) , tolerance = 1e-10)
  expect_equal(as.numeric(coef(b)) , as.numeric(sapply(split(eusilc , eusilc$hsize) , by_laeken)) , tolerance = 1e-10)
  expect_equal(as.numeric(coef(r$mean)) , by_laeken(eusilc) , tolerance = 1e-10)
  full <- as.matrix(weights(rep , "analysis"))
  hand <- apply(full , 2 , function(w) laeken::gini(eusilc$eqincome[w > 0] , weights = w[w > 0])$value / 100)
  expect_equal(as.numeric(r$replicates) , as.numeric(hand) , tolerance = 1e-10)
})

test_that("the estimators are the same in database-backed designs" , {
  skip_if_not_installed("RSQLite")
  # the whole sample, a domain, and all the domains
  results <- function(d , estimator) list(
    svygini(~ eqincome , d , estimator = estimator) ,
    svygini(~ eqincome , subset(d , hsize == 1) , estimator = estimator) ,
    svyby(~ eqincome , ~ hsize , d , svygini , estimator = estimator))
  memory <- list(linearized_design() , replicate_design())
  with_database("eusilc" , function(linearized , replicates) {
    database <- list(linearized , replicates)
    for (type in 1:2) {
      for (estimator in c("osier" , "eurostat")) {
        a <- results(memory[[type]] , estimator)
        b <- results(database[[type]] , estimator)
        for (i in seq_along(a)) {
          expect_equal(coef(b[[i]]) , coef(a[[i]]) , tolerance = 1e-10)
          expect_equal(as.numeric(SE(b[[i]])) , as.numeric(SE(a[[i]])) , tolerance = 1e-10)
        }
      }
      expect_equal(as.numeric(coef(svygini(~ eqincome , database[[type]] , estimator = "eurostat"))) , by_laeken(eusilc_data()) , tolerance = 1e-10)
    }
  })
})

test_that("the default is the estimator of osier" , {
  eusilc <- eusilc_data()
  des <- linearized_design()
  rep <- replicate_design()
  for (d in list(des , rep , subset(des , age >= 80)))
    expect_identical(svygini(~ eqincome , d) , svygini(~ eqincome , d , estimator = "osier"))
  o <- order(eusilc$eqincome)
  y <- eusilc$eqincome[o]
  w <- eusilc$rb050[o]
  hand <- sum((2 * cumsum(w) - 1) * y * w) / (sum(w) * sum(w * y)) - 1
  expect_equal(as.numeric(coef(svygini(~ eqincome , des))) , hand , tolerance = 1e-10)
})

test_that("an unknown estimator stops, also in the internal functions" , {
  y <- c(1 , 2 , 2 , 3 , 9 , 15 , 4)
  w <- c(3 , 1 , 5 , 2 , 4 , 2 , 0)
  for (d in list(linearized_design() , replicate_design())) {
    expect_error(svygini(~ eqincome , d , estimator = "other") , "eurostat")
    expect_error(svyby(~ eqincome , ~ hsize , d , svygini , estimator = "other") , "eurostat")
  }
  expect_error(convey:::CalcGini(y , w , "other") , "eurostat")
  expect_error(convey:::CalcGini_IF(y , w , "other") , "eurostat")
  expect_identical(convey:::CalcGini(y , w) , convey:::CalcGini(y , w , "osier"))
  expect_identical(convey:::CalcGini_IF(y , w) , convey:::CalcGini_IF(y , w , "osier"))
})

test_that("the scale of the weights matters only in the default estimator" , {
  y <- c(1 , 2 , 2 , 3 , 9 , 15)
  w <- c(3 , 1 , 5 , 2 , 4 , 2)
  designs <- function(k) {
    d <- svydesign(ids = ~ 1 , weights = ~ w , data = data.frame(y , w = k * w))
    lapply(list(d , as.svrepdesign(d , type = "JK1")) , convey_prep)
  }
  for (type in 1:2) for (k in c(1 / 17 , 2 , 1000)) {
    a <- svygini(~ y , designs(1)[[type]] , estimator = "eurostat")
    b <- svygini(~ y , designs(k)[[type]] , estimator = "eurostat")
    expect_equal(coef(b) , coef(a) , tolerance = 1e-10)
    expect_equal(as.numeric(SE(b)) , as.numeric(SE(a)) , tolerance = 1e-10)
    expect_false(isTRUE(all.equal(coef(svygini(~ y , designs(k)[[type]])) , coef(svygini(~ y , designs(1)[[type]])))))
  }

  # weights of one, or repeated records
  estimate <- convey:::CalcGini
  expect_equal(estimate(y , rep(1 , 6) , "eurostat") , estimate(y , rep(1 , 6)) , tolerance = 1e-12)
  expect_equal(estimate(y , w , "eurostat") , estimate(rep(y , w) , rep(1 , sum(w))) , tolerance = 1e-12)
})

test_that("Langel and Tille (2013), equations 8 and 12" , {
  y <- c(1 , 2 , 2 , 3 , 9 , 15 , 4)
  w <- c(3 , 1 , 5 , 2 , 4 , 2 , 0)
  N <- sum(w)
  Y <- sum(w * y)
  G <- sum(outer(w , w) * abs(outer(y , y , "-"))) / (2 * N * Y)
  Nk <- sapply(y , function(v) sum(w[y <= v]))
  Yk <- sapply(y , function(v) sum((w * y)[y <= v])) / Nk
  z <- (2 * Nk * (y - Yk) + Y - N * y - G * (Y + y * N)) / (N * Y)
  z[w == 0] <- 0
  expect_equal(convey:::CalcGini(y , w , "eurostat") , G , tolerance = 1e-12)
  expect_equal(convey:::CalcGini_IF(y , w , "eurostat") , z , tolerance = 1e-12)
})
