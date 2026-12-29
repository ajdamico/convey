# properties that the measures must have, whatever the way they are computed

skip_on_cran()

m <- c(one_number() , decompositions())
values <- function(x) as.numeric(unlist(coef(x)))
errors <- function(x) as.numeric(unlist(SE(x)))
prepared <- function(x) convey_prep(small_design(x))

test_that("the unit of the incomes" , {
  x <- small_data()
  d <- prepared(x)
  x$y <- 3 * x$y
  tripled <- prepared(x)
  # these are incomes, and the others are ratios. fixed thresholds must change with the unit
  incomes <- c("arpt" , "poormed" , "iqalpha" , "isq")
  for (name in names(m)[!grepl("abs$" , names(m))]) {
    a <- m[[name]](~ y , d)
    b <- m[[name]](~ y , tripled)
    size <- if (name %in% incomes) 3 else 1
    expect_equal(values(b) , size * values(a) , tolerance = 1e-8 , info = name)
    expect_equal(errors(b) , size * errors(a) , tolerance = 1e-8 , info = name)
  }
  for (z in c(11000 , 20000)) {
    expect_same_estimates(svyfgt(~ y , tripled , g = 1 , abs_thresh = 3 * z) , svyfgt(~ y , d , g = 1 , abs_thresh = z) , 1e-8)
    expect_same_estimates(svywatts(~ y , tripled , abs_thresh = 3 * z) , svywatts(~ y , d , abs_thresh = z) , 1e-8)
    expect_same_estimates(
      quietly(svyrich(~ y , tripled , type_measure = "Cha" , g = 1 , abs_thresh = 3 * z)) ,
      quietly(svyrich(~ y , d , type_measure = "Cha" , g = 1 , abs_thresh = z)) , 1e-8
    )
  }
})

test_that("a population repeated twice" , {
  x <- small_data()
  twice <- rbind(x , x)
  twice$rb030 <- seq_len(nrow(twice))
  d <- prepared(x)
  dd <- prepared(twice)
  for (name in names(m)) {
    a <- values(m[[name]](~ y , d))
    b <- values(m[[name]](~ y , dd))
    # a sum of incomes doubles. the formulas of svygini and svyzenga have a term for each
    # observation, which gets smaller in larger samples
    if (name == "isq") a <- 2 * a
    expect_equal(b , a , tolerance = if (name %in% c("gini" , "zenga")) 2e-3 else 1e-8 , info = name)
  }
})

inequality <- list(
  gini = function(d) svygini(~ y , d) ,
  gini.eurostat = function(d) svygini(~ y , d , estimator = "eurostat") ,
  zenga = function(d) svyzenga(~ y , d) ,
  langel = function(d) svyzenga(~ y , d , estimator = "langel") ,
  atkinson.half = function(d) svyatk(~ y , d , epsilon = 0.5) ,
  atkinson.1 = function(d) svyatk(~ y , d , epsilon = 1) ,
  gei.0 = function(d) svygei(~ y , d , epsilon = 0) ,
  gei.1 = function(d) svygei(~ y , d , epsilon = 1) ,
  gei.2 = function(d) svygei(~ y , d , epsilon = 2) ,
  jdiv = function(d) svyjdiv(~ y , d) ,
  qsr = function(d) svyqsr(~ y , d)
)

test_that("inequality: equal incomes, and transfers from the rich to the poor" , {
  x <- small_data()
  x$rb050 <- 100
  d <- prepared(x)
  equal <- x
  equal$y <- 20000
  equal <- prepared(equal)
  # the poorest gets a part of the income of the richest, and the mean is the same
  transfer <- x
  rich <- which.max(x$y)
  poor <- which.min(x$y)
  transfer$y[c(rich , poor)] <- x$y[c(rich , poor)] + c(-1 , 1) * (x$y[rich] - x$y[poor]) / 10
  transfer <- prepared(transfer)
  for (name in names(inequality)) {
    f <- inequality[[name]]
    # see the test above for svygini and svyzenga
    least <- switch(name , qsr = 1 , gini = 1 / nrow(x) , 0)
    if (!(name %in% c("zenga" , "qsr" , "gini"))) expect_equal(values(f(equal)) , least , tolerance = 1e-10 , info = name)
    if (name == "gini") expect_lte(abs(values(f(equal))) , least)
    expect_lt(values(f(transfer)) , values(f(d)))
    expect_gt(values(f(d)) , least)
  }
})

test_that("poverty: the poor get richer, and the others too" , {
  x <- small_data()
  d <- prepared(x)
  richer <- function(rows) {
    x$y[rows] <- x$y[rows] * 1.02
    prepared(x)
  }
  poverty <- list(
    fgt0 = function(d) svyfgt(~ y , d , g = 0 , abs_thresh = 11000) ,
    fgt1 = function(d) svyfgt(~ y , d , g = 1 , abs_thresh = 11000) ,
    fgt2 = function(d) svyfgt(~ y , d , g = 2 , abs_thresh = 11000) ,
    watts = function(d) svywatts(~ y , d , abs_thresh = 11000)
  )
  # people who are poor before and after
  poor <- which(x$y < 10000)
  for (name in names(poverty)) {
    f <- poverty[[name]]
    expect_same_estimates(f(richer(x$y > 11000)) , f(d) , info = name)
    if (name == "fgt0") expect_same_estimates(f(richer(poor)) , f(d))
    else expect_lt(values(f(richer(poor))) , values(f(d)))
  }
})

# the properties of Alkire and Foster (2011)
test_that("multidimensional poverty" , {
  x <- afc_data()
  md <- multidimensional(list(y = 10000 , wealth = 9000 , water.liters = 50) , weights = c(2 , 1 , 1) , k = 2)
  # only numbers have a gap
  x$water.liters <- ifelse(x$nowater , 20 , 80)
  afc <- function(x , g = 0) svyafc(md , prepared(x) , g = g)
  count <- 2 * (x$y < 10000) + (x$wealth < 9000) + x$nowater
  poor <- count >= 2
  before <- lapply(0:2 , function(g) afc(x , g))
  same <- function(x , what) for (g in 0:2) expect_same_estimates(afc(x , g) , before[[g + 1]] , info = paste(what , g))

  # focus: what happens to who is not poor, or in dimensions without deprivation
  z <- x
  rows <- !poor & x$wealth < 9000
  expect_gt(sum(rows) , 10)
  z$wealth[rows] <- 50000
  same(z , "deprived in wealth, and not poor")
  z <- x
  rows <- poor & x$wealth >= 9000
  expect_gt(sum(rows) , 10)
  z$wealth[rows] <- 2 * z$wealth[rows]
  same(z , "poor, and not deprived in wealth")

  # monotonicity: the poor have smaller gaps, and then one deprivation less
  z <- x
  rows <- which(poor & x$wealth < 8000)
  z$wealth[rows] <- z$wealth[rows] + 500
  expect_same_estimates(afc(z) , before[[1]])
  for (g in 1:2) {
    expect_equal(coef(afc(z , g))[1:2] , coef(before[[g + 1]])[1:2])
    expect_lt(coef(afc(z , g))[[3]] , coef(before[[g + 1]])[[3]])
  }
  z <- x
  z$water.liters[poor & count > 2] <- 80
  # they are still poor, with a lower intensity
  still <- 2 * (z$y < 10000) + (z$wealth < 9000) + (z$water.liters < 50) >= 2
  expect_equal(still , poor)
  expect_equal(coef(afc(z))[[1]] , coef(before[[1]])[[1]])
  expect_true(all(coef(afc(z))[2:3] < coef(before[[1]])[2:3]))

  # more people are poor with a lower k, and the largest gaps count less with a higher g
  M0 <- coef(svyafc(md , prepared(x) , k = 1:4))
  expect_true(all(diff(M0[grepl("^H" , names(M0))]) < 0))
  expect_true(all(diff(vapply(before , function(a) coef(a)[[3]] , 0)) < 0))

  # the same people twice, and the sum of the groups
  twice <- rbind(x , x)
  twice$rb030 <- seq_len(nrow(twice))
  for (g in 0:2) expect_equal(coef(afc(twice , g)) , coef(before[[g + 1]]))
  groups <- svyby(formula(md) , ~ ag , prepared(x) , svyafc , md = md)
  share <- prop.table(tapply(x$rb050 , x$ag , sum))
  estimates <- matrix(coef(groups) , 2)
  expect_equal(colSums(estimates[, c(1 , 3)] * as.vector(share)) , unname(coef(before[[1]])[c(1 , 3)]))
})
