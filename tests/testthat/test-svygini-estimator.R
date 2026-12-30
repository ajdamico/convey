# the estimator of eurostat, which does not depend on the scale of the weights

skip_on_cran()

library(survey)
library(laeken)

data(eusilc)
names(eusilc) <- tolower(names(eusilc))
des <- convey_prep(svydesign(ids = ~ rb030 , strata = ~ db040 , weights = ~ rb050 , data = eusilc))
set.seed(1)
rep <- convey_prep(as.svrepdesign(des , type = "bootstrap" , replicates = 20))
by_laeken <- function(x) gini(x$eqincome , weights = x$rb050)$value / 100

test_that("estimator = 'eurostat' matches laeken" , {
  a <- svygini(~ eqincome , des , estimator = "eurostat")
  b <- svyby(~ eqincome , ~ hsize , des , svygini , estimator = "eurostat")
  r <- svygini(~ eqincome , rep , estimator = "eurostat" , return.replicates = TRUE)
  expect_equal(as.numeric(coef(a)) , by_laeken(eusilc) , tolerance = 1e-10)
  expect_equal(as.numeric(coef(b)) , as.numeric(sapply(split(eusilc , eusilc$hsize) , by_laeken)) , tolerance = 1e-10)
  expect_equal(as.numeric(coef(r$mean)) , by_laeken(eusilc) , tolerance = 1e-10)
  full <- as.matrix(weights(rep , "analysis"))
  hand <- apply(full , 2 , function(w) gini(eusilc$eqincome[w > 0] , weights = w[w > 0])$value / 100)
  expect_equal(as.numeric(r$replicates) , as.numeric(hand) , tolerance = 1e-10)
})

test_that("the estimators are the same in database-backed designs" , {
  skip_if_not_installed("RSQLite")
  dbfile <- tempfile()
  conn <- DBI::dbConnect(RSQLite::SQLite() , dbfile)
  on.exit({
    DBI::dbDisconnect(conn)
    unlink(dbfile)
  })
  DBI::dbWriteTable(conn , "eusilc" , eusilc)
  dbd <- convey_prep(svydesign(ids = ~ rb030 , strata = ~ db040 , weights = ~ rb050 ,
    data = "eusilc" , dbname = dbfile , dbtype = "SQLite"))
  dbr <- convey_prep(svrepdesign(weights = ~ rb050 , repweights = rep$repweights , scale = rep$scale ,
    rscales = rep$rscales , type = "bootstrap" , combined.weights = FALSE ,
    data = "eusilc" , dbname = dbfile , dbtype = "SQLite"))
  on.exit({
    DBI::dbDisconnect(dbd$db$connection)
    DBI::dbDisconnect(dbr$db$connection)
  } , add = TRUE , after = FALSE)

  # the whole sample, a domain, and all the domains
  measures <- function(d , estimator) list(
    svygini(~ eqincome , d , estimator = estimator) ,
    svygini(~ eqincome , subset(d , hsize == 1) , estimator = estimator) ,
    svyby(~ eqincome , ~ hsize , d , svygini , estimator = estimator))
  for (estimator in c("osier" , "eurostat")) for (type in 1:2) {
    a <- measures(list(des , rep)[[type]] , estimator)
    b <- measures(list(dbd , dbr)[[type]] , estimator)
    for (i in seq_along(a)) {
      expect_equal(coef(b[[i]]) , coef(a[[i]]) , tolerance = 1e-10)
      expect_equal(as.numeric(SE(b[[i]])) , as.numeric(SE(a[[i]])) , tolerance = 1e-10)
    }
  }
  expect_equal(as.numeric(coef(svygini(~ eqincome , dbd , estimator = "eurostat"))) , by_laeken(eusilc) , tolerance = 1e-10)
  expect_equal(as.numeric(coef(svygini(~ eqincome , dbr , estimator = "eurostat"))) , by_laeken(eusilc) , tolerance = 1e-10)
})

test_that("the default is the estimator of osier" , {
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
  for (d in list(des , rep)) {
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
