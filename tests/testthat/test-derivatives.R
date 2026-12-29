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
      gei.half = function(formula , design , ...) svygei(formula , design , epsilon = 0.5 , ...) ,
      geidec.half = function(formula , design , ...) svygeidec(formula , ~ ag , design , epsilon = 0.5 , ...) ,
      gei.1 = function(formula , design , ...) svygei(formula , design , epsilon = 1 , ...) ,
      gei.2 = function(formula , design , ...) svygei(formula , design , epsilon = 2 , ...) ,
      geidec.0 = function(formula , design , ...) svygeidec(formula , ~ ag , design , epsilon = 0 , ...) ,
      geidec.2 = function(formula , design , ...) svygeidec(formula , ~ ag , design , epsilon = 2 , ...) ,
      geidec.minus = function(formula , design , ...) svygeidec(formula , ~ ag , design , epsilon = -1 , ...) ,
      fgtdec.half = function(formula , design , ...) svyfgtdec(formula , design , g = 2.5 , abs_thresh = 12000 , ...) ,
      fgtdec.3 = function(formula , design , ...) svyfgtdec(formula , design , g = 3 , abs_thresh = 12000 , ...)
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

    # other values of g. dh is the derivative of the score with respect to the line
    a <- svyfgt(~ y , s , g = 2 , type_thresh = type , linearized = TRUE)
    hand <- by_hand(pmax(1 - y / z , 0) ^ 2 , sum((w * 2 * (1 - y / z) * y / z ^ 2)[y <= z]) / N)
    expect_same_scale(linearized(a) , hand , info = type)
    line.lin <- if (type == "relm") lines$relm$lin else -0.6 * ((y <= q) - 0.5) / (sum(wf) * density_by_hand(y , wf , q , "robust"))
    scores <-
      list(
        list("Cha" , 0.3 , function(y) 1 - (z / y) ^ 0.3 , function(y) -0.3 * z ^ -0.7 / y ^ 0.3) ,
        list("Cha" , 3 , function(y) 1 - (z / y) ^ 3 , function(y) -3 * z ^ 2 / y ^ 3) ,
        list("FGTT1" , 0.5 , function(y) sqrt(1 - z / y) , function(y) -0.5 / (y * sqrt(1 - z / y))) ,
        list("FGTT2" , 2 , function(y) (y / z - 1) ^ 2 , function(y) -2 * (y / z - 1) * y / z ^ 2)
      )
    rich <- y > z
    for (k in scores) {
      a <- without_warning(svyrich(~ y , s , type_measure = k[[1]] , g = k[[2]] , percent = 0.6 , type_thresh = type , linearized = TRUE) , "Brzezinski")
      h <- dh <- 0 * y
      h[rich] <- k[[3]](y[rich])
      dh[rich] <- k[[4]](y[rich])
      hand <- by_hand(h , 0) + sum(w * dh) / N * line.lin
      expect_same_scale(linearized(a) , hand , info = paste(type , k[[1]] , k[[2]]))
    }
  }
})

# incomes rounded to 500, so that many people have the income of the line
test_that("other quantiles, and people exactly at the line, by hand" , {
  y <- rounded <- pmax(round(x$y / 500) * 500 , 500)
  wf <- x$rb050
  w <- ifelse(x$age < 60 , wf , 0)
  inside <- w != 0
  quantile_by_hand <- function(w , p) {
    o <- order(y)
    y[o][which(cumsum(w[o]) / sum(w) >= p)[1]]
  }
  lin_quantile <- function(w , p , q , density = density_by_hand(y[w != 0] , w[w != 0] , q))
    ifelse(w != 0 , -((y <= q) - p) / (sum(w) * density) , 0)
  N <- sum(w)
  designs <- lapply(small_prepared()[c("linearized" , "replicates")] , function(d) subset(update(d , y5 = rounded) , age < 60))

  for (p in c(0.4 , 0.5)) for (percent in c(0.6 , 1)) for (strict in c(FALSE , TRUE)) {
    q <- quantile_by_hand(wf , p)
    t <- percent * q
    lin.t <- percent * lin_quantile(wf , p , q)
    poor <- if (strict) y < t else y <= t
    if (percent == 1) expect_gt(sum(y == t & inside) , 5)
    rate <- sum(w[poor]) / N
    lin.rate <- inside * (poor - rate) / N + density_by_hand(y[inside] , w[inside] , t) * lin.t
    m <- quantile_by_hand(w * poor , 0.5)
    lin.m <- (lin.rate / 2 - inside * ((y <= m) - rate / 2) / N) / density_by_hand(y[inside] , w[inside] , m)
    gap <- sum(w * poor * (1 - y / t)) / N
    watts <- sum(w * poor * log(t / y)) / N
    hand <-
      list(
        arpr = list(rate , lin.rate) ,
        poormed = list(m , lin.m) ,
        rmpg = list(1 - m / t , m / t ^ 2 * lin.t - lin.m / t) ,
        fgt1 = list(gap , inside * (poor * (1 - y / t) - gap) / N + sum((w * y)[poor]) / t ^ 2 / N * lin.t) ,
        watts = list(watts , inside * (poor * log(t / y) - watts) / N + sum(w[poor]) / t / N * lin.t)
      )
    calls <-
      list(
        arpr = function(d , ...) svyarpr(~ y5 , d , ...) ,
        poormed = function(d , ...) svypoormed(~ y5 , d , ...) ,
        rmpg = function(d , ...) svyrmpg(~ y5 , d , ...) ,
        fgt1 = function(d , ...) svyfgt(~ y5 , d , g = 1 , type_thresh = "relq" , ...) ,
        watts = function(d , ...) svywatts(~ y5 , d , type_thresh = "relq" , ...)
      )
    for (name in names(calls)) for (k in names(designs)) {
      info <- paste(name , k , p , percent , strict)
      a <- without_warning(calls[[name]](designs[[k]] , quantiles = p , percent = percent , strict = strict , linearized = TRUE) , "experimental")
      expect_equal(as.numeric(coef(a)) , hand[[name]][[1]] , info = info)
      expect_same_scale(as.numeric(attr(a , "linearized")) , as.numeric(hand[[name]][[2]]) , info = info)
    }
    # the threshold and the ratio of medians use only the domain
    if (percent == 0.6 && !strict) for (k in names(designs)) {
      a <- svyarpt(~ y5 , designs[[k]] , quantiles = p , linearized = TRUE)
      q <- quantile_by_hand(w , p)
      expect_equal(as.numeric(coef(a)) , 0.6 * q)
      expect_same_scale(as.numeric(attr(a , "linearized")) , 0.6 * lin_quantile(w , p , q) , info = k)

      a <- svyrmir(~ y5 , designs[[k]] , age = ~ age , agelim = 40 , quantiles = p , linearized = TRUE)
      # the bandwidth is the one of the domain
      h <- sqrt(sum(w * (y - sum(w * y) / N) ^ 2) / N) * N ^ -0.2
      lin.group <- function(w , q) lin_quantile(w , p , q , sum(w * dnorm((q - y) / h)) / (sum(w) * h))
      old <- w * (x$age >= 40)
      young <- w * (x$age < 40)
      q.old <- quantile_by_hand(old , p)
      q.young <- quantile_by_hand(young , p)
      expect_equal(as.numeric(coef(a)) , q.old / q.young)
      expect_same_scale(as.numeric(attr(a , "linearized")) , (lin.group(old , q.old) - q.old / q.young * lin.group(young , q.young)) / q.young , info = k)
    }
  }

  # the replicates estimate the threshold with the same quantile
  d <- designs$replicates
  full <- update(small_prepared()$replicates , y5 = rounded)
  rw <- weights(full , "analysis")
  for (name in c("svypoormed" , "svyrmpg" , "svyarpr")) {
    a <- match.fun(name)(~ y5 , d , quantiles = 0.4 , return.replicates = TRUE)
    hand <- apply(rw , 2 , function(b) {
      t <- 0.6 * quantile_by_hand(b , 0.4)
      b <- b * inside
      m <- quantile_by_hand(b * (y <= t) , 0.5)
      switch(name , svypoormed = m , svyrmpg = 1 - m / t , svyarpr = sum(b[y <= t]) / sum(b))
    })
    expect_equal(as.numeric(a$replicates) , as.numeric(hand) , info = name)
  }
})

# the decompositions with a relative threshold, in a domain. t is the threshold and dt its
# linearized variable, and the components come from totals of the poor
test_that("components of the decompositions with a relative threshold, by hand" , {
  d <- small_prepared()$linearized
  s <- subset(d , age < 60)
  y <- x$y
  wf <- x$rb050
  inside <- x$age < 60
  w <- wf * inside
  N <- sum(w)
  o <- order(y)
  q <- y[o][which(cumsum(wf[o]) / sum(wf) >= 0.5)[1]]
  for (rule in c("N" , "robust")) for (type in c("relq" , "relm")) {
    if (type == "relq") {
      t <- 0.6 * q
      dt <- -0.6 * ((y <= q) - 0.5) / (sum(wf) * density_by_hand(y , wf , q , rule))
    } else {
      t <- 0.6 * sum(wf * y) / sum(wf)
      dt <- 0.6 * (y - t / 0.6) / sum(wf)
    }
    poor <- inside & y <= t
    density <- density_by_hand(y[inside] , w[inside] , t , rule)
    gap <- ifelse(poor , 1 - y / t , 0)
    # the mean of h in the domain, and its linearized variable
    mean_of <- function(h , slope) list(value = sum(w * h) / N , lin = inside * (h - sum(w * h) / N) / N + slope * dt)
    H <- mean_of(1 * poor , density)
    P1 <- mean_of(gap , sum((w * y)[poor]) / t ^ 2 / N)
    compare <- function(a , b , info) {
      info <- paste(type , rule , info)
      expect_equal(as.numeric(coef(a)) , vapply(b , function(z) z$value , 0) , info = info)
      for (i in seq_along(b)) expect_same_scale(as.numeric(attr(a , "linearized")[, i]) , b[[i]]$lin , info = paste(info , i))
      # the people outside the domain count, because the threshold depends on them
      lin <- vapply(b , function(z) z$lin , numeric(length(y)))
      expect_equal(as.numeric(SE(a)) , as.numeric(SE(svytotal(lin , small_design()))) , info = info)
    }

    igr <- list(value = P1$value / H$value , lin = P1$lin / H$value - P1$value * H$lin / H$value ^ 2)
    for (g in c(2 , 2.5 , 3)) {
      Pg <- mean_of(gap ^ g , sum((w * g * (1 - y / t) ^ (g - 1) * y)[poor]) / t ^ 2 / N)
      R <- Pg$value * H$value ^ (g - 1) / P1$value ^ g
      E <- list(
        value = (R - 1) / (g ^ 2 - g) ,
        lin = R / (g ^ 2 - g) * (Pg$lin / Pg$value + (g - 1) * H$lin / H$value - g * P1$lin / P1$value)
      )
      a <- without_warning(svyfgtdec(~ y , s , g = g , type_thresh = type , bandwidth = rule , linearized = TRUE) , "experimental")
      compare(a , list(Pg , H , P1 , igr , E) , paste("fgt" , g))
    }

    # the gap ratio is the logarithm of the line over the mean income of the poor
    logs <- ifelse(poor , log(y) , 0)
    A <- c(sum(w * poor) , sum(w * poor * y) , sum(w * logs))
    W <- mean_of(ifelse(poor , log(t / y) , 0) , H$value / t)
    dlogmean <- poor * (y / A[2] - 1 / A[1]) + N * density * (t / A[2] - 1 / A[1]) * dt
    Q <- list(value = log(t * A[1] / A[2]) , lin = dt / t - dlogmean)
    L <- list(
      value = log(A[2] / A[1]) - A[3] / A[1] ,
      lin = dlogmean - (logs - poor * A[3] / A[1]) / A[1] - N * density / A[1] * (log(t) - A[3] / A[1]) * dt
    )
    a <- without_warning(svywattsdec(~ y , s , type_thresh = type , bandwidth = rule , linearized = TRUE) , "experimental")
    compare(a , list(W , H , Q , L) , "watts")
  }
})
