# Published values, and formulas of papers written here without functions of the package.
# The comparisons with vardpoor are in the files of the measures, and the one with table 1
# of Langel and Tille (2012) is in test-svyzenga.R.

# some of the measures are experimental (see test-experimental.R)
quiet <- function(x) suppressWarnings(x , classes = "convey_experimental")

### examples with a few people, which also run on cran -------------------------

test_that("svywatts: Haughton and Khandker (2009), Handbook on Poverty and Inequality, chapter 4" , {
  index <- function(y)
    round(coef(quiet(svywatts(~ y , svydesign(~ 1 , weights = ~ w , data = data.frame(y = y , w = 1)) , abs_thresh = 125)))[[1]] , 3)
  expect_equal(index(c(100 , 110 , 150 , 160)) , 0.088)
  expect_equal(index(c(110 , 120 , 150 , 160)) , 0.042)
  expect_equal(index(c(90 , 120 , 150 , 160)) , 0.092)
})

# the paper has no microdata. two groups of poor people are built to have its headcount
# ratio (H), poverty gap (P1) and squared poverty gap (P2), all of them rounded.
test_that("svyfgtdec: Aristondo, Lasso de la Vega and Urrutia (2010), table 1" , {
  table1 <-
    data.frame(
      H = c(0.188 , 0.170 , 0.156 , 0.126) ,
      P1 = c(0.0522 , 0.0455 , 0.0377 , 0.0274) ,
      P2 = c(0.0213 , 0.0187 , 0.0144 , 0.0093) ,
      gap = c(0.277 , 0.268 , 0.242 , 0.218) ,
      inequality = c(0.239 , 0.268 , 0.290 , 0.280) ,
      P3 = c(0.0106 , 0.0094 , 0.0069 , 0.0040) ,
      inequality3 = c(0.277 , 0.315 , 0.352 , 0.341)
    )
  for (i in seq_len(nrow(table1))) {
    p <- table1[i ,]
    m <- p$P1 / p$H
    s <- sqrt(p$P2 / p$H - m ^ 2)
    # share of the first group, small enough for its gap to be positive
    q <- if (s < m) 0.5 else 0.99 * m ^ 2 / (m ^ 2 + s ^ 2)
    gaps <- c(m - s * sqrt((1 - q) / q) , m + s * sqrt(q / (1 - q)))
    x <- data.frame(y = c(100 * (1 - gaps) , 500) , w = 1e5 * c(p$H * c(q , 1 - q) , 1 - p$H))
    a <- as.numeric(coef(quiet(svyfgtdec(~ y , svydesign(~ 1 , weights = ~ w , data = x) , g = 2 , abs_thresh = 100))))
    expect_equal(a[1:3] , c(p$P2 , p$H , p$P1))
    expect_equal(a[4] , p$gap , tolerance = 0.001 / p$gap)
    # the rounding of the totals changes this one by up to 0.005
    expect_lt(abs(a[5] - p$inequality) , 0.005)

    # g = 3: two groups of the same size, whose mean gap and mean cubed gap are the ones of the table
    s <- sqrt((p$P3 / p$H - m ^ 3) / (3 * m))
    x <- data.frame(y = c(100 * (1 - m - s) , 100 * (1 - m + s) , 500) , w = 1e5 * c(p$H / 2 , p$H / 2 , 1 - p$H))
    a <- as.numeric(coef(quiet(svyfgtdec(~ y , svydesign(~ 1 , weights = ~ w , data = x) , g = 3 , abs_thresh = 100))))
    expect_equal(a[1:3] , c(p$P3 , p$H , p$P1))
    # the values that the rounding of the three totals allows
    half <- expand.grid(H = c(-1 , 1) * 5e-4 , P1 = c(-1 , 1) * 5e-5 , P3 = c(-1 , 1) * 5e-5)
    limits <- ((p$P3 + half$P3) * (p$H + half$H) ^ 2 / (p$P1 + half$P1) ^ 3 - 1) / 6
    expect_gt(p$inequality3 , min(limits) - 5e-4)
    expect_lt(p$inequality3 , max(limits) + 5e-4)
    expect_gt(a[5] , min(limits))
    expect_lt(a[5] , max(limits))
  }
})

### the data of laeken --------------------------------------------------------

# a function, because the data are only needed outside cran
published_design <- function()
  once("published" , convey_prep(svydesign(~ db030 , strata = ~ db040 , weights = ~ rb050 , data = eusilc_data() , nest = TRUE)))

# estimates only. the paper has one standard error, from a bootstrap with 100 replicates.
test_that("Alfons and Templ (2013), Journal of Statistical Software 54(15), and the vignettes of laeken" , {
  skip_on_cran()
  skip_if_not_installed("laeken")
  d <- linearized_design()
  sexes <- c("female" , "male")
  ages <- cut(eusilc_data()$age , c(-1 , 16 , 25 , 50 , 65 , Inf) , right = FALSE)
  d <- update(d , group = factor(paste(as.integer(ages) , eusilc_data()$rb090) , paste(rep(1:5 , each = 2) , sexes)))
  expect_published <- function(value , published , digits)
    expect_equal(round(as.numeric(value) , digits) , published , tolerance = 1e-12)
  by <- function(fun , domains) coef(svyby(~ eqincome , domains , d , fun))
  for_percent <- function(fun) vapply(c(0.4 , 0.5 , 0.7) , function(p) coef(fun(~ eqincome , d , percent = p))[[1]] , 0)

  expect_published(coef(svyarpt(~ eqincome , d)) , 10859.24 , 2)
  expect_published(for_percent(svyarpt) , c(7239.491 , 9049.363 , 12669.109) , 3)

  expect_published(100 * coef(svyarpr(~ eqincome , d)) , 14.44422 , 5)
  expect_published(100 * for_percent(svyarpr) , c(4.766885 , 7.988134 , 21.856379) , 6)
  expect_published(100 * by(svyarpr , ~ db040) , c(19.53984 , 13.08627 , 13.84362 , 13.78734 , 14.37464 , 15.30819 , 10.88977 , 17.23468 , 16.53731) , 5)
  expect_published(100 * by(svyarpr , ~ group) , c(18.948125 , 17.973597 , 16.703016 , 16.156673 , 15.220300 , 9.638359 , 12.941125 , 8.221154 , 21.252184 , 12.046903) , 6)

  expect_published(100 * coef(svyrmpg(~ eqincome , d)) , 18.9286 , 4)
  expect_published(100 * by(svyrmpg , ~ db040) , c(12.32438 , 13.12787 , 17.48023 , 28.89533 , 15.53486 , 19.58447 , 19.47177 , 23.35608 , 26.96706) , 5)
  expect_published(100 * by(svyrmpg , ~ group) , c(19.05696 , 19.05696 , 32.93985 , 23.70534 , 20.78422 , 18.19213 , 21.34382 , 18.92860 , 14.48597 , 15.34966) , 5)

  # laeken has the estimator of eurostat, which is not the default of svygini
  gini <- function(...) svygini(... , estimator = "eurostat")
  expect_published(100 * coef(gini(~ eqincome , d)) , 26.48962 , 5)
  expect_published(100 * by(gini , ~ db040) , c(32.05489 , 25.49448 , 25.93737 , 25.01652 , 23.71190 , 25.24881 , 25.49202 , 28.94944 , 28.74120) , 5)

  expect_published(coef(svyqsr(~ eqincome , d)) , 3.970004 , 6)
  expect_published(by(svyqsr , ~ db040) , c(5.008486 , 3.562404 , 3.824539 , 3.768393 , 3.464305 , 3.586046 , 3.668289 , 4.654743 , 4.366511) , 6)

  # the published gender pay gap does not use the weights: the call has the argument "weigths"
  ses <- ses_data()
  ses$one <- 1
  expect_published(coef(svygpg(~ earningshour , svydesign(~ 1 , weights = ~ one , data = ses) , sex = ~ sex)) , 0.2517759 , 7)
})

### formulas of the papers ----------------------------------------------------

# compares a result with an estimate and the linearized variable of a formula. the standard
# error of the formula is the one of the total of the linearized variable.
expect_formula <- function(result , estimate , linearized , design , info = NULL , tolerance = 1e-8) {
  expect_equal(coef(result)[[1]] , estimate , info = info)
  expect_equal(as.numeric(SE(result))[1] , as.numeric(SE(svytotal(linearized , design))) , info = info , tolerance = tolerance)
}

# smallest income with a cumulative share of the weights of at least a
quantile_by_hand <- function(y , w , a) {
  o <- order(y)
  y[o][which(cumsum(w[o]) / sum(w) >= a)[1]]
}
# bandwidth and density with a gaussian kernel, in Osier (2009)
bandwidth_by_hand <- function(y , w) sqrt(sum(w * (y - sum(w * y) / sum(w)) ^ 2) / sum(w)) * sum(w) ^ -0.2
density_at <- function(at , y , w , h = bandwidth_by_hand(y , w)) sum(w * dnorm(at , y , h)) / sum(w)

test_that("Osier (2009), Survey Research Methods 3(3), appendices 1, 2.2, 3.2, 4.2 and 5" , {
  skip_on_cran()
  skip_if_not_installed("laeken")
  d <- published_design()
  x <- eusilc_data()
  y <- x$eqincome
  w <- x$rb050
  # each formula returns the estimate and its linearized variable
  quantile_of <- function(v , a , h = bandwidth_by_hand(y , v)) {
    q <- quantile_by_hand(y , v , a)
    list(q , ifelse(v > 0 , -((y <= q) - a) / (sum(v) * density_at(q , y , v , h)) , 0))
  }
  ratio <- function(a , b) list(a[[1]] / b[[1]] , (b[[1]] * a[[2]] - a[[1]] * b[[2]]) / b[[1]] ^ 2)
  check <- function(result , formula , info) expect_formula(result , formula[[1]] , formula[[2]] , d , info)

  median <- quantile_of(w , 0.5)
  line <- lapply(median , function(z) 0.6 * z)
  check(svyarpt(~ eqincome , d) , line , "svyarpt")
  for (a in c(0.2 , 0.5 , 0.8)) check(svyiqalpha(~ eqincome , d , alpha = a) , quantile_of(w , a) , paste("svyiqalpha" , a))

  domains <- list(all = rep(TRUE , nrow(x)) , women = x$rb090 == "female" , old = x$age >= 65)
  for (name in names(domains)) {
    k <- domains[[name]]
    s <- d[k ,]
    v <- w * k
    N <- sum(v)
    total <- sum(v * y)

    # equation 46
    z <- line[[1]]
    rate <- sum(v * (y <= z)) / N
    rate <- list(rate , k * ((y <= z) - rate) / N + density_at(z , y , v) * line[[2]])
    check(svyarpr(~ eqincome , s) , rate , paste("svyarpr" , name))

    # equation 48
    m <- quantile_by_hand(y , v * (y <= z) , 0.5)
    m <- list(m , (0.5 * rate[[2]] - k * ((y <= m) - 0.5 * rate[[1]]) / N) / density_at(m , y , v))
    check(svypoormed(~ eqincome , s) , m , paste("svypoormed" , name))

    # equation 47
    gap <- ratio(m , line)
    check(svyrmpg(~ eqincome , s) , list(1 - gap[[1]] , -gap[[2]]) , paste("svyrmpg" , name))

    # total income up to a quantile
    share <- function(a) {
      q <- quantile_of(v , a)
      below <- y <= q[[1]]
      list(sum(v * y * below) , k * y * below + sum(v * y * dnorm(q[[1]] , y , bandwidth_by_hand(y , v))) * q[[2]])
    }
    for (a in c(0.2 , 0.8)) check(svyisq(~ eqincome , s , alpha = a) , share(a) , paste("svyisq" , a , name))
    top <- share(0.8)
    check(svyqsr(~ eqincome , s) , ratio(list(total - top[[1]] , k * y - top[[2]]) , share(0.2)) , paste("svyqsr" , name))

    # gini coefficient
    o <- order(y)
    r <- g <- numeric(length(y))
    r[o] <- cumsum(v[o])
    g[o] <- cumsum((v * y)[o])
    gini <- sum((2 * r - 1) * y * v) / (N * total) - 1
    check(svygini(~ eqincome , s) , list(gini , k * (2 * (total - g + y * v + y * r) - y - (gini + 1) * (total + N * y)) / (N * total)) , paste("svygini" , name))
  }

  # not in the paper: the ratio of medians by age, with its rules for quantiles and ratios
  h <- bandwidth_by_hand(y , w)
  check(
    svyrmir(~ eqincome , d , age = ~ age , agelim = 65) ,
    ratio(quantile_of(w * (x$age >= 65) , 0.5 , h) , quantile_of(w * (x$age < 65) , 0.5 , h)) ,
    "svyrmir"
  )
})

test_that("svywatts: Zheng (2001), Journal of Econometrics 101(2), equations 21 and 22" , {
  skip_on_cran()
  skip_if_not_installed("laeken")
  y <- eusilc_data()$eqincome
  y <- y[y > 100]
  n <- length(y)
  d <- convey_prep(svydesign(~ 1 , weights = ~ w , data = data.frame(y = y , w = 1)))
  # the index, the mean of its square, and its derivative with respect to the line
  gap <- function(z) pmax(0 , log(z / y))
  index <- function(z) mean(gap(z))
  square <- function(z) mean(gap(z) ^ 2)
  slope <- function(z) mean(y <= z) / z
  check <- function(z , variance , ...) {
    a <- quiet(svywatts(~ y , d , ...))
    expect_equal(coef(a)[[1]] , index(z))
    # the survey package divides by n - 1
    expect_equal(as.numeric(SE(a)) , sqrt(variance / (n - 1)))
  }
  check(10000 , square(10000) - index(10000) ^ 2 , abs_thresh = 10000)
  q <- quantile_by_hand(y , rep(1 , n) , 0.5)
  z <- 0.6 * q
  b <- 0.6 * slope(z) / density_at(q , y , rep(1 , n))
  # the proportion of people up to the median, 0.5 in the paper
  p <- mean(y <= q)
  check(z , square(z) - index(z) ^ 2 - 2 * b * index(z) * (1 - p) + b ^ 2 * p * (1 - p) , type_thresh = "relq")
  z <- 0.6 * mean(y)
  b <- 0.6 * slope(z)
  check(z , square(z) - index(z) ^ 2 + 2 * b * (mean(y * gap(z)) - mean(y) * index(z)) + b ^ 2 * mean((y - mean(y)) ^ 2) , type_thresh = "relm")
})

test_that("svywattsdec: Blackburn (1989), the headcount times the income gap and the inequality of the poor" , {
  skip_on_cran()
  skip_if_not_installed("laeken")
  d <- subset(published_design() , eqincome > 100)
  x <- eusilc_data()[eusilc_data()$eqincome > 100 ,]
  poor <- x[x$eqincome <= 10000 ,]
  poor.mean <- sum(poor$rb050 * poor$eqincome) / sum(poor$rb050)
  headcount <- sum(poor$rb050) / sum(x$rb050)
  gap <- log(10000 / poor.mean)
  inequality <- sum(poor$rb050 * log(poor.mean / poor$eqincome)) / sum(poor$rb050)
  a <- quiet(svywattsdec(~ eqincome , d , abs_thresh = 10000))
  expect_equal(as.numeric(coef(a)) , c(headcount * (gap + inequality) , headcount , gap , inequality))
})

test_that("svyjdiv and svyjdivdec: Rohde (2016), JRSS A 179(3), equations 4 and 10" , {
  skip_on_cran()
  skip_if_not_installed("laeken")
  d <- subset(published_design() , eqincome > 100)
  x <- eusilc_data()
  k <- x$eqincome > 100
  w <- x$rb050 * k
  N <- sum(w)
  mean <- sum(w * x$eqincome) / N
  u <- ifelse(k , x$eqincome / mean , 1)
  j <- sum(w * (u - 1) * log(u)) / N
  # derivative of equation 4 with respect to the weight of each person
  lin <- k * ((u - 1) * log(u) - j - (u - 1) * sum(w * (u * log(u) + u - 1)) / N) / N
  expect_formula(quiet(svyjdiv(~ eqincome , d)) , j , lin , published_design())

  # within and between the regions
  g <- as.character(x$db040)
  people <- tapply(w , g , sum) / N
  income <- tapply(w * u , g , sum) / N
  r <- u / (income / people)[g]
  theil <- tapply(w * r * log(r) , g , sum) / (N * people)
  deviation <- -tapply(w * log(r) , g , sum) / (N * people)
  a <- quiet(svyjdivdec(~ eqincome , ~ db040 , d))
  expect_equal(as.numeric(coef(a)) , c(j , sum(income * theil + people * deviation) , sum((income - people) * log(income / people))))
})

test_that("svyjdiv: Rohde (2016), page 862, the variance of the logarithm in a lognormal distribution" , {
  skip_on_cran()
  z <- qnorm(stats::ppoints(50000))
  for (sigma in c(0.5 , 0.8)) {
    x <- data.frame(y = exp(sigma * z) , w = 1)
    expect_equal(coef(quiet(svyjdiv(~ y , svydesign(~ 1 , weights = ~ w , data = x))))[[1]] , sigma ^ 2 , tolerance = 1e-3)
  }
})
