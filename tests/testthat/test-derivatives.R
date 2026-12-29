skip_on_cran()

# The linearized variable of a person is the derivative of the estimate with respect to the
# weight of the person. Here it is compared with the change in the estimate when a weight
# changes a little. This does not use the formulas of the package.
#
# Estimates that depend on a quantile, or on the number of people below a relative threshold,
# jump when the weights change, so their linearized variables use a density instead. They
# are compared with the formulas written by hand.

x <- small_data()
people <- with_seed(6 , sort(sample(which(x$age < 60) , 6)))
outside <- with_seed(6 , sort(sample(which(x$age >= 60) , 2)))

test_that("linearized variables are derivatives of the estimates" , {
  m <- measures()
  smooth <- c("gpg" , "gini" , "gini.eurostat" , "zenga" , "zenga.langel" , "atk" , "gei" , "geidec" , "jdiv" , "jdivdec" , grep("[.](abs|relm)$" , names(m) , value = TRUE))
  # these have the proportion of poor people below a relative threshold
  smooth <- setdiff(smooth , c("fgtdec.relm" , "wattsdec.relm"))
  # values of the parameters that have a formula of their own
  other <-
    list(
      atk.1 = function(formula , design , ...) svyatk(formula , design , epsilon = 1 , ...) ,
      atk.2 = function(formula , design , ...) svyatk(formula , design , epsilon = 2 , ...) ,
      gei.1 = function(formula , design , ...) svygei(formula , design , epsilon = 1 , ...) ,
      gei.2 = function(formula , design , ...) svygei(formula , design , epsilon = 2 , ...) ,
      geidec.0 = function(formula , design , ...) svygeidec(formula , ~ ag , design , epsilon = 0 , ...) ,
      geidec.2 = function(formula , design , ...) svygeidec(formula , ~ ag , design , epsilon = 2 , ...)
    )
  m <- c(m , other)
  smooth <- c(smooth , names(other))
  design_with <- function(row = 1 , change = 0) {
    x$weight <- x$rb050
    x$weight[row] <- x$weight[row] + change
    subset(convey_prep(svydesign(~ rb030 , strata = ~ db040 , weights = ~ weight , data = x)) , age < 60)
  }
  # the estimate of zenga.langel has a rounding error of about 1e-12, much larger than the
  # ones of the other measures, so it needs a larger change
  changes <- c(small = 1e-3 , large = 1e-1) * x$rb050[1]
  rows <- c(people , outside)
  ups <- lapply(changes , function(h) lapply(rows , design_with , change = h))
  downs <- lapply(changes , function(h) lapply(rows , design_with , change = -h))
  now <- design_with()
  for (name in smooth) {
    size <- if (name == "zenga.langel") "large" else "small"
    change <- changes[[size]]
    up <- ups[[size]]
    down <- downs[[size]]
    lin <- attr(m[[name]](~ y , now , linearized = TRUE) , "linearized")
    for (i in seq_along(rows)) {
      slope <- (coef(m[[name]](~ y , up[[i]])) - coef(m[[name]](~ y , down[[i]]))) / (2 * change)
      difference <- abs(as.numeric(slope) - lin[rows[i] ,]) / apply(abs(lin) , 2 , max)
      expect_lt(max(difference) , 1e-7 , label = paste(name , "row" , rows[i] , max(difference)))
    }
  }
})

# density of the incomes of a domain, with a gaussian kernel
# the bandwidth of the rule "N" uses the standard deviation and the size of the population.
# the one of "robust", the default of svyrich(), the interquartile range and the sample size
density_by_hand <- function(y , w , at , rule = "N") {
  N <- sum(w)
  s <- sqrt(sum(w * (y - sum(w * y) / N) ^ 2) / N)
  o <- order(y)
  quartile <- function(p) y[o][which(cumsum(w[o]) / N >= p)[1]]
  h <- if (rule == "N") s * N ^ -0.2 else 0.9 * min(s , (quartile(0.75) - quartile(0.25)) / 1.34) * length(y) ^ -0.2
  sum(w * dnorm((at - y) / h)) / (N * h)
}

test_that("linearized variables that use a density, by hand" , {
  d <- small_prepared()$linearized
  s <- subset(d , age < 60)
  y <- x$y
  wf <- x$rb050
  w <- ifelse(x$age < 60 , wf , 0)
  linearized <- function(a) as.numeric(attr(a , "linearized"))

  # quantile
  q <- as.numeric(coef(svyiqalpha(~ y , d , alpha = 0.5)))
  lin.q <- -((y <= q) - 0.5) / (sum(wf) * density_by_hand(y , wf , q))
  expect_same_scale(linearized(svyiqalpha(~ y , d , alpha = 0.5 , linearized = TRUE)) , lin.q)

  # thresholds relative to the median and to the mean of the full sample
  mean <- sum(wf * y) / sum(wf)
  lines <-
    list(
      relq = list(z = 0.6 * q , lin = 0.6 * lin.q) ,
      relm = list(z = 0.6 * mean , lin = 0.6 * (y - mean) / sum(wf))
    )
  for (type in names(lines)) {
    z <- lines[[type]]$z
    N <- sum(w)
    inside <- w != 0
    # mean of h(y , z) in the domain, whose derivative with respect to z is slope
    by_hand <- function(h , slope)
      ifelse(inside , (h - sum(w * h) / N) / N , 0) + slope * lines[[type]]$lin

    rate <- by_hand(1 * (y <= z) , density_by_hand(y[inside] , w[inside] , z))
    a <- svyfgt(~ y , s , g = 0 , type_thresh = type , linearized = TRUE)
    expect_same_scale(linearized(a) , rate , info = type)
    if (type == "relq") expect_same_scale(linearized(svyarpr(~ y , s , linearized = TRUE)) , rate)

    a <- svyfgt(~ y , s , g = 1 , type_thresh = type , linearized = TRUE)
    hand <- by_hand(pmax(1 - y / z , 0) , sum(w * y * (y <= z)) / z ^ 2 / N)
    expect_same_scale(linearized(a) , hand , info = type)

    a <- svywatts(~ y , s , type_thresh = type , linearized = TRUE)
    hand <- by_hand(ifelse(y <= z , log(z / y) , 0) , sum(w * (y <= z)) / z / N)
    expect_same_scale(linearized(a) , hand , info = type)

    # richness, with the two rules for the bandwidth
    for (rule in c("N" , "robust")) {
      line.lin <- if (type == "relm") lines$relm$lin else -0.6 * ((y <= q) - 0.5) / (sum(wf) * density_by_hand(y , wf , q , rule))
      rich <- function(...) svyrich(~ y , s , percent = 0.6 , type_thresh = type , linearized = TRUE , ...)
      # derivative of the measure with respect to the line: -g / y in the first, the density in the second
      a <- rich(type_measure = "Cha" , g = 1 , bandwidth = rule)
      hand <- by_hand(pmax(1 - z / y , 0) , 0) - sum((w / y)[y > z]) / N * line.lin
      expect_same_scale(linearized(a) , hand , info = paste(type , rule))
      a <- rich(type_measure = "FGTT1" , g = 0 , bandwidth = rule)
      hand <- by_hand(1 * (y > z) , 0) - density_by_hand(y[inside] , w[inside] , z , rule) * line.lin
      expect_same_scale(linearized(a) , hand , info = paste(type , rule))
    }
  }
})
