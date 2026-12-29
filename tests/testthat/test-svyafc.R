# Alkire-Foster measures

# Alkire and others (2015), box 5.5: two societies with the same M0
box <- function(sanitation , nutrition)
  convey_prep(suppressWarnings(svydesign(
    ~ 1 ,
    data = data.frame(income = c(700 , 300 , 400 , 800) , schooling = c(14 , 13 , 3 , 1) , malnourished = nutrition , sanitation = sanitation)
  )))
box_object <- multidimensional(list(income = 500 , schooling = 5 , malnourished = TRUE , sanitation = FALSE) , k = 2)
box_societies <- list(
  X = box(c(TRUE , FALSE , FALSE , TRUE) , c(FALSE , FALSE , TRUE , FALSE)) ,
  other = box(c(TRUE , FALSE , TRUE , TRUE) , c(FALSE , FALSE , FALSE , TRUE))
)

test_that("Alkire and others (2015), box 5.5" , {
  expect_equal(coef(svyafc(box_object , box_societies$X)) , c(H = 1 / 2 , A = 3 / 4 , M0 = 3 / 8))
  expect_equal(coef(svyafc(box_object , box_societies$other)) , c(H = 3 / 4 , A = 1 / 2 , M0 = 3 / 8))
})

# table 5.6: four households, with the household size as weight, and weights of 1/6 and 1/18
test_that("Alkire and others (2015), table 5.6" , {
  X <- rbind(c(0 , 0 , 0 , 1 , 0 , 0 , 0 , 0 , 1 , 0) , c(1 , 1 , 0 , 1 , 1 , 0 , 1 , 0 , 1 , 1) , c(0 , 0 , 1 , 0 , 1 , 1 , 1 , 0 , 1 , 0) , c(1 , 0 , 0 , 1 , 1 , 0 , 0 , 0 , 1 , 1))
  colnames(X) <- c("sc" , "at" , "n" , "m" , "e" , "s" , "w" , "f" , "c" , "a")
  x <- data.frame(X , size = c(4 , 7 , 5 , 4) , region = c("urban" , "urban" , "rural" , "rural"))
  d <- convey_prep(svydesign(~ 1 , weights = ~ size , data = x))
  md <-
    multidimensional(
      stats::setNames(rep(list(TRUE) , 10) , colnames(X)) ,
      blocks = rep(c("education" , "health" , "living") , c(2 , 2 , 6)) , k = 1
    )
  afc <- function(d) suppressWarnings(svyafc(md , d))
  # 9 / 16 is 0.5625, which the book rounds to 0.563
  expect_equal(coef(afc(d)) , c(H = 0.8 , A = 9 / 16 , M0 = 0.45))
  expect_equal(round(coef(afc(subset(d , region == "urban"))) , 2) , c(H = 0.64 , A = 0.72 , M0 = 0.46))
  expect_equal(round(coef(afc(subset(d , region == "rural"))) , 2) , c(H = 1 , A = 0.44 , M0 = 0.44))
  # the uncensored rates
  rates <- suppressWarnings(summary(md , d , type = "dimensions"))$table$rate
  expect_equal(round(rates , 2) , c(0.55 , 0.35 , 0.25 , 0.75 , 0.80 , 0.25 , 0.60 , 0 , 1 , 0.55))
})

# output of Stata, with 7 digits, in slides 9 and 13 of Jindra (2015) and in issue #168 of
# ajdamico/convey. with g = 0, the results depend only on the number of women with each
# combination of deprivations, so the data (nlsw88) are not needed
test_that("Jindra (2015): estimates, standard errors and contributions" , {
  x <- expand.grid(wage = c(FALSE , TRUE) , collgrad = c(FALSE , TRUE) , hours = c(FALSE , TRUE))
  x <- x[rep(1:8 , c(430 , 24 , 1155 , 293 , 54 , 23 , 166 , 97)) , ]
  d <- convey_prep(svydesign(~ 1 , weights = rep(1 , nrow(x)) , data = x))
  runs <- list(
    list(weights = rep(1 / 3 , 3) , k = 1 / 3 , coef = c(0.8082070 , 0.4576895 , 0.3699078) , se = c(0.0083168 , 0.0045734 , 0.0053059) , contribution = c(0.176 , 0.688 , 0.137)) ,
    list(weights = c(0.5 , 0.25 , 0.25) , k = 0.5 , coef = c(0.2689563 , 0.7114428 , 0.1913470) , se = c(0.0093668 , 0.0068474 , 0.0069137) , contribution = c(0.509 , 0.324 , 0.167)) ,
    list(weights = c(0.5 , 0.25 , 0.25) , k = 0.75 , coef = c(0.1842105 , 0.8087167 , 0.1489741) , se = c(0.0081889 , 0.0052160 , 0.0066918) , contribution = c(0.618 , 0.292 , 0.090)) ,
    list(weights = c(0.5 , 0.25 , 0.25) , k = 0.1 , coef = c(0.8082070 , 0.4035596 , 0.3261597) , se = c(0.0083168 , 0.0055943 , 0.0056309) , contribution = c(0.299 , 0.585 , 0.116))
  )
  for (run in runs) {
    md <- multidimensional(list(wage = TRUE , collgrad = TRUE , hours = TRUE) , weights = run$weights , k = run$k)
    a <- suppressMessages(svyafc(md , d))
    expect_equal(unname(round(coef(a) , 7)) , run$coef)
    expect_equal(unname(round(SE(a) , 7)) , run$se)
    expect_equal(unname(round(coef(suppressMessages(svyafcdec(md , d))) , 3)) , run$contribution)
  }
})

skip_on_cran()

test_that("standard errors of a simple random sample (Alkire and others, 2015, 8.11, 8.14 and 8.17)" , {
  x <- afc_data()
  n <- nrow(x)
  d <- convey_prep(suppressWarnings(svydesign(~ 1 , data = x)))
  a <- svyafc(afc_dimensions(k = 2) , d)
  count <- ((x$y < 10000) + (x$school == "none") + x$nowater + (x$water != "pipe")) / 4
  poor <- count >= 0.5
  H <- mean(poor)
  M <- mean(count * poor)
  expect_equal(coef(a) , c(H = H , A = M / H , M0 = M))
  # equation 8.11 divides by n - 1 twice, and the usual variance of a mean by n and n - 1
  expect_equal(SE(a)[["M0"]] , sqrt(sum((count * poor - M) ^ 2)) / (n - 1) * sqrt((n - 1) / n))
  expect_equal(SE(a)[["H"]] , sqrt(H * (1 - H) / (n - 1)))
  v <- function(z) sum((z - mean(z)) ^ 2) / (n - 1)
  covariance <- sum((poor - H) * (count * poor - M)) / (n - 1)
  expect_equal(SE(a)[["A"]] , sqrt((M / H) ^ 2 * (v(poor) / H ^ 2 + v(count * poor) / M ^ 2 - 2 * covariance / (H * M)) / n))
})

test_that("the measures are the means and the ratio of survey" , {
  for (d in afc_designs())
    for (s in list(d , subset(d , ag == "old"))) {
      s <- update(
        s ,
        count = ((y < 10000) * 2 + (school == "none") + nowater + (water != "pipe")) / 5 ,
        poor = 1 * (count >= 0.4 - 1e-9) , cc = count * poor ,
        gap = ((y < 10000) * (1 - y / 10000) ^ 2 + (wealth < 9000) * (1 - wealth / 9000) ^ 2) / 2 ,
        poor2 = 1 * (y < 10000 | wealth < 9000)
      )
      a <- svyafc(afc_dimensions(weights = c(2 , 1 , 1 , 1)) , s , k = 2)
      m <- svymean(~ poor + cc , s)
      expect_equal(as.numeric(coef(a)[c("H" , "M0")]) , as.numeric(coef(m)))
      expect_equal(as.numeric(vcov(a)[c(1 , 3) , c(1 , 3)]) , as.numeric(vcov(m)))
      expect_equal(coef(a)[["A"]] , coef(svyratio(~ cc , ~ poor , s))[[1]])
      if (!has_replicates(d)) {
        expect_equal(SE(a)[["A"]] , SE(svyratio(~ cc , ~ poor , s))[[1]])
      }
      # M0 = H A, so the contrast has the same standard error
      expect_equal(unname(SE(svycontrast(a , quote(H * A)))[[1]]) , SE(a)[["M0"]] , tolerance = if (has_replicates(d)) 0.05 else 1e-8)

      b <- svyafc(multidimensional(list(y = 10000 , wealth = 9000)) , s , k = 0 , g = 2)
      m <- svymean(~ poor2 + gap , s)
      expect_equal(as.numeric(coef(b)[c("H" , "M2")]) , as.numeric(coef(m)))
      expect_equal(as.numeric(vcov(b)[c(1 , 3) , c(1 , 3)]) , as.numeric(vcov(m)))
    }
})

test_that("one dimension with a relative threshold is svyarpr() and svyfgt()" , {
  for (d in afc_designs())
    for (s in list(d , subset(d , ag == "old")))
      for (strict in c(TRUE , FALSE)) {
        md <- function(...) multidimensional(list(ym = list(... , strict = strict)) , k = 1 , na.rm = TRUE)
        a <- quietly(svyafc(md(type_thresh = "relq") , s , linearized = TRUE))
        b <- quietly(svyarpr(~ ym , s , strict = strict , na.rm = TRUE , linearized = TRUE))
        expect_equal(coef(a)[["H"]] , coef(b)[[1]])
        expect_equal(vcov(a)[1 , 1] , vcov(b)[1 , 1])
        expect_equal(unname(attr(a , "linearized")[, 1]) , as.vector(attr(b , "linearized")))
        for (type in c("relq" , "relm"))
          for (g in 0:2) {
            a <- quietly(svyafc(md(type_thresh = type , percent = 0.7) , s , g = g))
            b <- quietly(svyfgt(~ ym , s , g = g , type_thresh = type , percent = 0.7 , strict = strict , na.rm = TRUE))
            expect_equal(coef(a)[[3]] , coef(b)[[1]])
            expect_equal(vcov(a)[3 , 3] , vcov(b)[1 , 1])
          }
      }
})

test_that("the derivative with respect to a threshold is the change in the estimates" , {
  d <- afc_designs()$linearized
  md <- function(t) multidimensional(list(y = t , wealth = 11000 , nowater = TRUE)[1:length(dims)] , weights = c(2 , 1 , 1)[1:length(dims)] , k = k)
  for (g in 0:1) {
    dims <- if (g == 0) 1:3 else 1:2
    k <- if (g == 0) 2 else 3
    setup <- quietly(afc_setup(update(md(12000) , y = relq()) , d , k = k , g = g))
    t <- setup$relative$y$value
    # a kernel density with bandwidth h is close to the change over a window of about h
    h <- 1500
    means <- function(t) {
      a <- coef(svyafc(md(t) , d , g = g))
      c(a[["H"]] , a[["H"]] * a[["A"]] , a[[3]])
    }
    change <- (means(t + 1.2 * h) - means(t - 1.2 * h)) / (2.4 * h)
    slope <- afc_slope(setup , "y" , t , setup$w[setup$rows] , h)
    expect_equal(slope , change , tolerance = 0.12)
  }
})

test_that("linearized variables with relative thresholds, by hand" , {
  x <- afc_data()
  wf <- x$rb050
  w <- ifelse(x$ag == "old" , wf , 0)
  convex <- function(c) (exp(c) - 1) / (exp(1) - 1)
  for (type in c("relq" , "relm")) for (na in c("omit" , "not deprived")) for (domain in c(FALSE , TRUE)) {
    line <- line_by_hand(x$ym , wf , type)
    now <- if (domain) w else wf
    if (na == "omit") now[is.na(x$ym)] <- 0
    dims <- list(c(list(y = x$ym) , line) , list(y = x$wealth , t = 9000) , list(d = x$nowater))
    md <- multidimensional(list(ym = list(type_thresh = type) , wealth = 9000 , nowater = TRUE) , weights = c(2 , 1 , 1) , na.rm = na)
    for (kind in c("linearized" , "replicates")) {
      d <- afc_designs()[[kind]]
      if (domain) d <- subset(d , ag == "old")
      for (k in 1:3) for (case in c("g0" , "g1" , "g2" , "count_fun")) {
        # the gaps need numeric dimensions
        n <- if (case %in% c("g1" , "g2")) 2 else 3
        g <- switch(case , g1 = 1 , g2 = 2 , 0)
        fun <- if (case == "count_fun") convex
        hand <- afc_by_hand(dims[1:n] , c(2 , 1 , 1)[1:n] , k , g , now , if (is.null(fun)) identity else fun)
        info <- paste(type , na , domain , kind , k , case)
        a <- quietly(svyafc(md[1:n] , d , k = k , g = g , count_fun = fun , linearized = TRUE))
        expect_equal(as.numeric(coef(a)) , hand$measures$value , info = info)
        for (i in 1:3) expect_same_scale(as.numeric(attr(a , "linearized")[, i]) , hand$measures$lin[, i] , info = paste(info , i))
        if (is.null(fun)) {
          a <- quietly(svyafcdec(md[1:n] , d , k = k , g = g , linearized = TRUE))
          expect_equal(as.numeric(coef(a)) , hand$contributions$value , info = info)
          for (i in 1:n) expect_same_scale(as.numeric(attr(a , "linearized")[, i]) , hand$contributions$lin[, i] , info = paste(info , "contribution" , i))
        }
      }
    }
  }
})

test_that("design effects are the ones of survey" , {
  # the ones of the total of the linearized variable. the design has the rows of the full
  # sample, as with an absolute threshold in the other measures
  md <- multidimensional(list(y = relq() , wealth = 9000 , nowater = TRUE) , k = 1)
  d <- afc_designs()$linearized
  for (s in list(d , subset(d , ag == "old"))) for (deff in list(TRUE , "replace")) {
    calls <- list(
      measures = quietly(svyafc(md , s , deff = deff , linearized = TRUE)) ,
      contributions = quietly(svyafcdec(md , s , deff = deff , linearized = TRUE)) ,
      rates = quietly(svyafcdec(md , s , type = "censored" , deff = deff , linearized = TRUE))
    )
    for (name in names(calls)) {
      a <- calls[[name]]
      lin <- attr(a , "linearized")
      b <- svytotal(~ z1 + z2 + z3 , update(small_design(afc_data()) , z1 = lin[, 1] , z2 = lin[, 2] , z3 = lin[, 3]) , deff = deff)
      expect_equal(unname(diag(attr(a , "deff"))) , unname(diag(attr(b , "deff"))) , tolerance = 1e-6 , info = paste(name , deff))
    }
  }
})

test_that("linearized and replicate designs are close with several relative thresholds" , {
  d <- afc_designs()$linearized
  r <- convey_prep(with_seed(5 , as.svrepdesign(small_design(afc_data()) , type = "bootstrap" , replicates = 300)))
  md <- multidimensional(list(y = relq() , wealth = list(type_thresh = "relm" , percent = 0.5) , school.na = "secondary") , weights = c(2 , 1 , 1) , k = 2 , na.rm = TRUE)
  for (f in list(identity , function(d) subset(d , ag == "old"))) {
    a <- quietly(svyafc(md , f(d)))
    b <- quietly(svyafc(md , f(r)))
    expect_equal(coef(a) , coef(b))
    expect_equal(SE(a) , SE(b) , tolerance = 0.15)
  }
  md <- md[1:2]
  expect_equal(SE(quietly(svyafc(md , d , g = 1))) , SE(quietly(svyafc(md , r , g = 1))) , tolerance = 0.15)
})

test_that("svyby() gives the results of the domains, and their covariances" , {
  objects <- list(
    afc_dimensions(k = 2) ,
    multidimensional(list(y = relq() , school.na = "secondary" , wealth = ~ z) , k = 2 , na.rm = "not deprived")
  )
  for (d in afc_designs())
    for (md in objects) {
      a <- quietly(svyby(formula(md) , ~ ag , d , svyafc , md = md , covmat = TRUE))
      v <- vcov(a)
      for (g in 1:2) {
        b <- quietly(svyafc(md , subset(d , ag == levels(d$variables$ag)[g])))
        i <- g + c(0 , 2 , 4)
        expect_equal(unname(coef(a)[i]) , unname(coef(b)))
        expect_equal(unname(v[i , i]) , unname(vcov(b)))
      }
      expect_named(coef(a) , c("young:H" , "old:H" , "young:A" , "old:A" , "young:M0" , "old:M0"))
    }
  # covariances of the two kinds of design
  r <- convey_prep(with_seed(5 , as.svrepdesign(small_design(afc_data()) , type = "bootstrap" , replicates = 300)))
  md <- objects[[2]]
  difference <- function(d) SE(svycontrast(quietly(svyby(formula(md) , ~ ag , d , svyafc , md = md , covmat = TRUE)) , c("young:H" = 1 , "old:H" = -1)))[[1]]
  expect_equal(difference(afc_designs()$linearized) , difference(r) , tolerance = 0.15)
})

test_that("domains with nobody poor" , {
  # nobody is poor without being deprived in y
  md <- multidimensional(list(y = 9000 , wealth = 9000 , nowater = TRUE) , weights = c(2 , 1 , 1) , k = 3)
  for (d in afc_designs()) {
    d <- update(d , poor = 1 * (y < 9000 & (wealth < 9000 | nowater)) , group = ifelse(y < 9000 , "some" , "none"))
    expect_warning(a <- svyafc(md , subset(d , group == "none")) , "nobody is poor in this domain with `k` = 3")
    expect_equal(coef(a) , c(H = 0 , A = NA , M0 = 0))
    expect_equal(unname(SE(a)) , c(0 , NA , 0))
    for (covmat in c(FALSE , TRUE)) {
      expect_warning(b <- svyby(formula(md) , ~ group , d , svyafc , md = md , covmat = covmat) , "nobody is poor")
      m <- svyby(~ poor , ~ group , d , svymean , covmat = covmat)
      expect_equal(b$H , m$poor)
      expect_equal(b$se.H , as.vector(SE(m)))
      expect_true(is.na(b$A[1]) && is.na(b$se.A[1]) && b$se.A[2] > 0)
    }
    v <- vcov(b)
    expect_true(all(is.na(v[3 ,])) && all(is.na(v[, 3])) && !anyNA(v[-3 , -3]))
  }
})

test_that("replicates with nobody poor use the estimate of A" , {
  d <- afc_designs()$replicates
  # three poor people, who are not in all the replicates
  few <- which(d$variables$nowater)[1:3]
  d <- update(d , rare = seq_along(y) %in% few , group = ifelse(seq_along(y) %in% c(few , 1:400) , "a" , "b") , half = y < 11000)
  md <- multidimensional(list(rare = TRUE , half = TRUE) , weights = c(2 , 1) , k = 2)
  s <- subset(d , group == "a")
  expect_message(a <- svyafc(md , s , return.replicates = TRUE) , "nobody is poor in some replicates")
  expect_false(anyNA(a$replicates))
  s <- update(s , poor = 1 * rare , cc = poor * (2 + half) / 3)
  m <- svymean(~ poor + cc , s)
  expect_equal(unname(SE(a)[c(1 , 3)]) , unname(SE(m)))
  expect_message(b <- svyby(formula(md) , ~ group , d , svyafc , md = md , covmat = TRUE) , "replicates") |> expect_warning("nobody")
  expect_equal(b$se.H[1] , SE(m)[[1]])
})

test_that("k: several values, tolerance, and messages" , {
  d <- afc_designs()$linearized
  md <- afc_dimensions(weights = rep(0.1 , 4))
  # 0.1 + 0.1 + 0.1 is above 0.3
  a <- svyafc(md , d , k = c(0 , 0.1 , 0.2 , 0.3 , 0.4))
  b <- svyafc(afc_dimensions() , d , k = 0:4)
  expect_equal(numbers(a) , numbers(b))
  expect_named(coef(b)[1:4] , c("H_0" , "A_0" , "M0_0" , "H_1"))
  expect_equal(unname(coef(b)[1:3]) , unname(coef(b)[4:6]))
  for (k in 1:4) expect_equal(unname(coef(b)[3 * k + 1:3]) , unname(coef(svyafc(afc_dimensions() , d , k = k))))
  thirds <- multidimensional(list(y = 10000 , nowater = TRUE , school = "primary") , weights = rep(1 / 3 , 3))
  expect_equal(numbers(svyafc(thirds , d , k = 1)) , numbers(svyafc(update(thirds , weights = NULL) , d , k = 3)))

  expect_warning(a <- svyafc(afc_dimensions() , d) , "`k` was not set" , fixed = TRUE)
  expect_equal(numbers(a) , numbers(svyafc(afc_dimensions() , d , k = 0)))
  expect_silent(svyafc(afc_dimensions(k = 1) , d))
  # the one of the call comes first
  expect_equal(numbers(svyafc(afc_dimensions(k = 1) , d , k = 2)) , numbers(svyafc(afc_dimensions(k = 2) , d)))
  expect_message(svyafc(afc_dimensions() , d , k = 1 / 3) , "same as any deprivation")
  expect_error(svyafc(afc_dimensions() , d , k = 5) , "k = 5 is above 4, the total of the weights.*numbers between 0 and 4")
  expect_error(svyafc(afc_dimensions() , d , k = c(1 , 5 , 6)) , "k = 5, 6 is above 4")
  expect_error(svyafc(afc_dimensions() , d , k = -1) , "k = -1 is below 0")
  expect_error(svyafc(afc_dimensions() , d , k = c(1 , NA)) , "missing values")
})

test_that("with weights of 1, k counts dimensions, also with blocks" , {
  d <- afc_designs()$linearized
  blocks <- list(money = "y" , education = "school" , housing = c("nowater" , "water"))
  md <- afc_dimensions(blocks = blocks , weights = rep(1 , 4) , k = 2)
  expect_equal(numbers(svyafc(md , d)) , numbers(svyafc(afc_dimensions(k = 2) , d)))
  expect_equal(weights(md , by = "block") , c(money = 1 , education = 1 , housing = 2))
  expect_named(coef(svyafcdec(md , d , level = "block")) , names(blocks))
  expect_output(print(md) , "poor: at least 2 of 4")
})

test_that("the formula is optional with md=" , {
  md <- afc_dimensions(k = 2)
  for (d in afc_designs()[c("linearized" , "replicates")]) {
    expect_equal(numbers(svyafc(design = d , md = md)) , numbers(svyafc(md , d)))
    expect_equal(numbers(svyafc(formula(md) , d , md = md)) , numbers(svyafc(md , d)))
    expect_equal(numbers(svyafcdec(design = d , md = md)) , numbers(svyafcdec(md , d)))
  }
  expect_error(svyafc(design = d) , "thresholds are missing")
  expect_error(svyafcdec(design = d) , "thresholds are missing")
  expect_error(svyafc(~ y , d , md = md) , "same variables")
  expect_error(svyafc(md , d , md = md) , "only one of them")
})

test_that("missing values" , {
  dims <- list(y = 10000 , school.na = "secondary" , water.na = list(deprived = "well"))
  for (d in afc_designs()) {
    x <- d$variables
    out <- is.na(x$school.na) | is.na(x$water.na)
    expect_true(all(is.na(numbers(svyafc(multidimensional(dims , k = 2) , d)))))
    a <- svyafc(multidimensional(dims , k = 2 , na.rm = "omit") , d)
    expect_equal(numbers(a) , numbers(svyafc(multidimensional(dims , k = 2) , subset(d , !out))))
    expect_equal(numbers(a) , numbers(svyafc(multidimensional(dims , k = 2) , d , na.rm = TRUE)))
    extra <- attr(a , "extra")
    expect_equal(extra$people , sum(out))
    expect_equal(extra$share , sum(x$rb050[out]) / sum(x$rb050) , tolerance = 0.02)
    expect_equal(unname(extra$dimensions) , c(0 , 80 , 60))
    expect_output(print(a) , paste(sum(out) , "people with a missing dimension .* left out. most in `school.na`: 80"))

    b <- svyafc(multidimensional(dims , k = 2 , na.rm = "not deprived") , d)
    filled <- update(d , school.na = replace(school.na , is.na(school.na) , "secondary") , water.na = replace(water.na , is.na(water.na) , "pipe"))
    expect_equal(numbers(b) , numbers(svyafc(multidimensional(dims , k = 2) , filled)))
    # a missing threshold is a missing dimension
    d <- update(d , z.na = replace(z , 1:50 , NA))
    expect_equal(attr(svyafc(multidimensional(list(y = ~ z.na) , k = 1 , na.rm = TRUE) , d) , "extra")$people , 50)
    # the threshold does not depend on the other dimensions
    r <- quietly(svyafc(multidimensional(list(ym = relq() , school.na = "primary") , k = 1 , na.rm = TRUE) , d))
    expect_equal(attr(r , "dimensions")$threshold[1] , coef(svyarpt(~ ym , d , na.rm = TRUE))[[1]])
  }
})

test_that("count_fun" , {
  f <- function(c) (exp(c) - 1) / (exp(1) - 1)
  for (d in afc_designs()) {
    a <- svyafc(afc_dimensions() , d , k = 0 , count_fun = f)
    b <- svyafc(afc_dimensions() , d , k = 0)
    expect_named(coef(a) , c("H" , "A" , "index"))
    expect_equal(numbers(svyafc(afc_dimensions() , d , k = 0 , count_fun = identity)) , numbers(b))
    m <- svymean(~ loss , update(d , loss = f(((y < 10000) + (school == "none") + nowater + (water != "pipe")) / 4)))
    expect_equal(coef(a)[["index"]] , coef(m)[[1]])
    expect_equal(SE(a)[["index"]] , SE(m)[[1]])
  }
  d <- afc_designs()$linearized
  expect_error(svyafc(afc_dimensions() , d , k = 0 , count_fun = exp) , "give 0")
  expect_error(svyafc(afc_dimensions() , d , k = 0 , count_fun = function(c) sum(c)) , "one finite number")
  expect_error(svyafc(afc_dimensions() , d , k = 0 , g = 1 , count_fun = f) , "replaces")
})

test_that("count_fun with a step, whatever the rounding" , {
  # one person with each set of deprivations
  x <- expand.grid(a = c(FALSE , TRUE) , b = c(FALSE , TRUE) , c = c(FALSE , TRUE))
  d <- convey_prep(suppressWarnings(svydesign(~ 1 , data = x)))
  step <- function(at) function(c) 1 * (c >= at)
  sets <- rbind(c(1 , 1 , 6) , c(1 , 4 , 1) , c(3 , 3 , 1) , c(1 , 1 , 1) , c(7 , 2 , 9) , c(2 , 3 , 8))
  lost <- 0
  for (i in seq_len(nrow(sets))) for (unit in c(1 , 10 , 7 , 18)) {
    whole <- sets[i ,]
    weights <- whole / unit
    lost <- lost + sum(drop(as.matrix(x) %*% (weights / sum(weights)))[8] < 1)
    md <- multidimensional(list(a = TRUE , b = TRUE , c = TRUE) , weights = weights)
    index <- function(at) coef(quietly(svyafc(md , d , k = 0 , count_fun = step(at))))[["index"]]
    expect_equal(index(1) , 1 / 8 , info = paste(whole , unit))
    # the share of the first two dimensions, and of the first one
    for (some in list(1:2 , 1)) {
      reach <- drop(as.matrix(x) %*% whole) >= sum(whole[some])
      expect_equal(index(sum(whole[some]) / sum(whole)) , mean(reach) , info = paste(whole , unit))
    }
  }
  # sums of the shares would lose some of them
  expect_gt(lost , 0)
  # weights that are not multiples of a simple fraction: who has all the deprivations is found
  x <- as.data.frame(expand.grid(rep(list(c(FALSE , TRUE)) , 5)))
  d <- convey_prep(suppressWarnings(svydesign(~ 1 , data = x)))
  for (unit in c(29 , 47 , 101 , 110 , 209 , 218 , 227 , 263 , 317 , 398)) {
    md <- multidimensional(stats::setNames(rep(list(TRUE) , 5) , names(x)) , weights = sqrt(2:6) / unit)
    expect_equal(coef(quietly(svyafc(md , d , k = 0 , count_fun = step(1))))[["index"]] , 1 / 32 , info = paste("unit" , unit))
  }

  # the sample and the replicates agree, also with a relative threshold: the index is the
  # poverty rate with the same cutoff
  md <- multidimensional(list(y = relq() , nowater = TRUE , wealth = 9000 , water = list(deprived = c("well" , "river"))) , weights = c(1 , 1 , 6 , 2) / 10)
  for (d in afc_designs()) for (cut in c(1 , 0.8 , 0.2)) {
    a <- quietly(svyafc(md , d , k = 0 , count_fun = step(cut)))
    b <- quietly(svyafc(md , d , k = cut))
    expect_equal(coef(a)[["index"]] , coef(b)[["H"]] , info = paste("cut" , cut))
    expect_equal(SE(a)[["index"]] , SE(b)[["H"]] , info = paste("cut" , cut))
  }
})

test_that("arguments and experimental features" , {
  d <- afc_designs()$linearized
  md <- afc_dimensions(k = 2)
  expect_error(svyafc(~ y , d , cutoffs = list(1) , k = 1) , "multidimensional")
  expect_error(svyafc(~ y , d , dimw = 1) , "dimw")
  expect_error(svyafc(~ y + school , d , md = md) , "same variables")
  expect_error(svyafc(~ y + school , d) , "thresholds are missing")
  expect_error(svyafc(md , d , md = md) , "only one")
  expect_error(svyafc(md , d , g = 1) , "`school`.*`water`")
  expect_error(svyafc(md , d , g = -1) , "greater")
  expect_equal(numbers(svyafc(formula(md) , d , md = md)) , numbers(svyafc(md , d)))

  expect_silent(svyafc(md , d))
  expect_silent(svyafc(multidimensional(list(y = 10000) , k = 1) , d , g = 2))
  experimental <- function(...) expect_warning(... , class = "convey_experimental")
  experimental(svyafc(update(md , y = relq()) , d))
  experimental(svyafc(update(md , y = list(abs_thresh = 1e4 , strict = FALSE)) , d))
  experimental(svyafc(md , d , bandwidth = "n"))
  experimental(svyafc(md , d , count_fun = identity))
})

test_that("linearized variables, design effects and printed output" , {
  md <- multidimensional(list(y = relq() , nowater = TRUE) , k = 1)
  for (d in afc_designs()) {
    s <- subset(d , ag == "old")
    a <- quietly(svyafc(md , s , return.if = "linearized" , deff = TRUE))
    lin <- attr(a , "linearized")
    expect_equal(dim(lin) , c(nrow(d) , 3))
    if (!has_replicates(d)) {
      total <- function(v) SE(svytotal(v , d))
      expect_equal(as.vector(total(lin)) , unname(SE(a)))
    }
    expect_equal(dim(attr(a , "deff")) , c(3 , 3))
    rif <- attr(quietly(svyafc(md , s , return.if = "rif")) , "rif")
    w <- weights(d , "sampling")
    # the share of the population up to the estimated median is not exactly one half
    expect_equal(colSums(rif * w) / sum(weights(s , "sampling")) , coef(a) , tolerance = 1e-3)
    expect_output(print(a) , "poor: at least 1 of 2")
    expect_output(print(a) , "estimated thresholds: y")
    expect_output(print(quietly(svyafc(md , s , k = 1:2))) , "k = 2")
  }
})

test_that("database-backed designs" , {
  skip_if_not_installed("RSQLite")
  with_database("eusilc" , function(linearized , replicates) {
    md <- multidimensional(list(eqincome = ~ age , hy050n = 500 , pb220a = list(deprived = c("EU" , "Other"))) , k = 1 , na.rm = TRUE)
    designs <- list(list(linearized , linearized_design()) , list(replicates , replicate_design()))
    for (pair in designs) {
      a <- lapply(pair , function(d) svyafc(md , d))
      expect_equal(numbers(a[[1]]) , numbers(a[[2]]))
      a <- lapply(pair , function(d) svyby(formula(md) , ~ rb090 , d , svyafc , md = md , covmat = TRUE))
      # the levels of rb090 are in alphabetical order in the database
      order <- match(names(coef(a[[1]])) , names(coef(a[[2]])))
      expect_equal(coef(a[[1]]) , coef(a[[2]])[order])
      expect_equal(unname(vcov(a[[1]])) , unname(vcov(a[[2]])[order , order]))
      expect_equal(summary(md , pair[[1]])$table , summary(md , pair[[2]])$table)

      # relative thresholds, also in a domain
      rel <- update(md , eqincome = relq() , hy050n = list(type_thresh = "relm"))
      for (f in list(identity , function(d) subset(d , age > 40))) {
        a <- lapply(pair , function(d) quietly(svyafc(rel , f(d))))
        expect_equal(numbers(a[[1]]) , numbers(a[[2]]))
        expect_equal(attr(a[[1]] , "dimensions")$threshold , attr(a[[2]] , "dimensions")$threshold)
      }
    }
  })
})

test_that("the results of the branch svyafc" , {
  cases <- branch_cases()
  stored <- readRDS("reference-svyafc.rds")
  expect_equal(nrow(stored) , nrow(cases))
  for (i in seq_len(nrow(cases))) {
    case <- cases[i , ]
    md <- multidimensional(branch_thresholds[[case$variables]] , weights = branch_weights[[case$variables]] , na.rm = "omit")
    # k = 0.3 can be the same as any deprivation, which gives a message
    a <- suppressMessages(svyafc(md , branch_design(case) , k = case$k , g = case$g))
    now <- unname(c(coef(a) , SE(a)))
    # the old function gives H and A only with g = 0
    these <- if (case$g == 0) 1:6 else c(3 , 6)
    expect_equal(now[these] , unname(stored[i , these]) , tolerance = 1e-10 , info = paste(unlist(case) , collapse = " "))
  }
})

test_that("kinds of replicate weights" , {
  x <- afc_data()
  # 40 groups of people in each stratum, for the jackknife
  x$group <- rep_len(1:40 , nrow(x))
  lin <- svydesign(ids = ~ group , strata = ~ db040 , weights = ~ rb050 , data = x , nest = TRUE)
  boot <- small_replicates(small_design(x))
  combined <-
    svrepdesign(
      data = x , weights = ~ rb050 , repweights = as.matrix(boot$repweights) * x$rb050 , type = "bootstrap" ,
      combined.weights = TRUE , scale = boot$scale , rscales = boot$rscales , mse = boot$mse
    )
  objects <- list(
    afc_dimensions(k = 2) ,
    multidimensional(list(y = relq() , wealth = list(type_thresh = "relm") , nowater = TRUE) , k = 2)
  )
  for (md in objects) {
    # the same replicates, stored in other ways
    a <- quietly(svyafc(md , convey_prep(boot)))
    expect_equal(numbers(quietly(svyafc(md , convey_prep(small_replicates(small_design(x) , compress = FALSE))))) , numbers(a))
    expect_equal(numbers(quietly(svyafc(md , suppressWarnings(convey_prep(combined))))) , numbers(a))

    for (mse in c(FALSE , TRUE)) {
      r <- convey_prep(as.svrepdesign(lin , type = "JKn" , mse = mse))
      b <- quietly(svyafc(md , r , return.replicates = TRUE))
      expect_equal(coef(b) , coef(quietly(svyafc(md , convey_prep(lin)))))
      # the variance by hand, from the replicates
      center <- if (mse) coef(b) else colMeans(b$replicates)
      dev <- sweep(unclass(b$replicates) , 2 , center)
      expect_equal(unname(vcov(b)) , unname(r$scale * crossprod(dev * r$rscales , dev)))
      # for means, the jackknife is close to the linearization. it is not for a quantile
      if (!any(is_relative(md)))
        expect_equal(SE(b) , SE(svyafc(md , convey_prep(lin))) , tolerance = 0.02)
    }
  }
})

test_that("svyby() with several k, empty groups and missing values in one group" , {
  md <- afc_dimensions(k = 2)
  for (d in afc_designs()) {
    a <- svyby(formula(md) , ~ ag , d , svyafc , md = md , k = 1:2 , covmat = TRUE)
    for (g in 1:2) {
      b <- svyafc(md , subset(d , ag == levels(d$variables$ag)[g]) , k = 1:2)
      expect_equal(unname(coef(a)[seq(g , 12 , 2)]) , unname(coef(b)))
      expect_equal(unname(vcov(a)[seq(g , 12 , 2) , seq(g , 12 , 2)]) , unname(vcov(b)))
    }

    # a level without people
    e <- update(d , ag = factor(ag , c("young" , "nobody" , "old")))
    b <- svyby(formula(md) , ~ ag , e , svyafc , md = md , covmat = TRUE , drop.empty.groups = FALSE)
    expect_equal(as.character(b$ag) , c("young" , "nobody" , "old"))
    expect_true(all(is.na(b[2 , c("H" , "A" , "M0")])))
    a <- svyby(formula(md) , ~ ag , d , svyafc , md = md , covmat = TRUE)
    expect_equal(b$H[-2] , a$H)
    full <- c(1 , 3 , 4 , 6 , 7 , 9)
    expect_equal(unname(vcov(b)[full , full]) , unname(vcov(a)))

    # with na.rm = "keep", the other group has its estimates
    e <- update(d , y = ifelse(ag == "old" & seq_along(y) %% 50 == 0 , NA , y))
    for (covmat in c(FALSE , TRUE)) {
      b <- svyby(formula(md) , ~ ag , e , svyafc , md = md , covmat = covmat)
      expect_equal(unname(coef(b)[c(1 , 3 , 5)]) , unname(coef(a)[c(1 , 3 , 5)]))
      expect_equal(unname(as.matrix(SE(b))[1 ,]) , unname(as.matrix(SE(a))[1 ,]))
      expect_true(all(is.na(coef(b)[c(2 , 4 , 6)])))
    }
    v <- vcov(b)
    expect_equal(unname(v[c(1 , 3 , 5) , c(1 , 3 , 5)]) , unname(vcov(a)[c(1 , 3 , 5) , c(1 , 3 , 5)]))
    expect_true(all(is.na(v[c(2 , 4 , 6) ,])))
  }
})

test_that("bandwidth" , {
  d <- afc_designs()$linearized
  one <- multidimensional(list(y = relq()) , k = 1)
  two <- multidimensional(list(y = relq() , nowater = TRUE) , k = 1)
  se <- numeric(0)
  for (b in list("N" , "n" , "robust" , 800)) {
    a <- quietly(svyafc(one , d , bandwidth = b))
    expect_equal(SE(a)[["H"]] , SE(quietly(svyarpr(~ y , d , strict = TRUE , bandwidth = b)))[[1]])
    se <- c(se , SE(quietly(svyafc(two , d , bandwidth = b)))[["H"]])
  }
  expect_false(anyDuplicated(se) > 0)
  # a rule gives the same as its value
  h <- h_fun(d$variables$y , weights(d , "sampling") , "robust")
  expect_equal(SE(quietly(svyafc(two , d , bandwidth = h)))[["H"]] , se[3])
  # replicate designs do not use it
  r <- afc_designs()$replicates
  expect_equal(numbers(quietly(svyafc(two , r , bandwidth = 1))) , numbers(quietly(svyafc(two , r))))
  expect_error(svyafc(two , d , bandwidth = "none") , "bandwidth")
})

test_that("people exactly at k are poor, whatever the rounding" , {
  # weights that are multiples of 1/720, as the ones of the IPQV of IBGE. for each set of
  # deprivations, k is the sum of its weights, so whoever has them must be poor
  w <- c(10 , 5 , 20 , 40 , 35 , 90 , 144) / 720
  sets <- as.matrix(expand.grid(rep(list(c(FALSE , TRUE)) , length(w))))[-1 ,]
  colnames(sets) <- paste0("v" , seq_along(w))
  d <- convey_prep(suppressWarnings(svydesign(~ 1 , data = as.data.frame(sets))))
  md <- multidimensional(stats::setNames(rep(list(TRUE) , length(w)) , colnames(sets)) , weights = w)
  whole <- drop(sets %*% round(720 * w))
  k <- unique(whole)
  H <- coef(suppressMessages(svyafc(md , d , k = k / 720)))[seq(1 , 3 * length(k) , 3)]
  expect_equal(unname(H) , vapply(k , function(z) mean(whole >= z) , 0))
  # without a tolerance, some of them would be lost
  counts <- drop(sets %*% (w / sum(w)))
  lost <- vapply(k , function(z) sum(whole >= z & counts < z / 720 / sum(w)) , 0)
  expect_gt(sum(lost) , 0)
})

test_that("a very small k is any deprivation" , {
  for (d in afc_designs()) {
    a <- quietly(svyafc(afc_dimensions() , d , k = 0))
    for (k in c(1e-15 , 1e-10 , 1e-8)) expect_equal(numbers(quietly(svyafc(afc_dimensions() , d , k = k))) , numbers(a) , info = paste("k" , k))
  }
})

test_that("arguments that are not of the expected type" , {
  d <- afc_designs()$linearized
  md <- afc_dimensions(k = 1)
  expect_error(svyafc(formula(md) , d , md = list(1)) , "created by multidimensional")
  expect_error(svyafc(md , d , count_fun = 2) , "must be a function")
  expect_error(svyafc(md , d , k = "a") , "one or more numbers")
  # close values of k have different names
  expect_named(coef(svyafc(md , d , k = c(1 , 1.00001)))[c(1 , 4)] , c("H_1" , "H_1.00001"))
  expect_output(print(svyafc(md , d , na.rm = "omit")) , "missing values: none")
  a <- svyafc(multidimensional(list(school.na = "primary" , nowater = TRUE) , k = 1 , na.rm = "not deprived") , d)
  expect_output(print(a) , "taken as not deprived in it")
  r <- svyafc(md , afc_designs()$replicates , return.replicates = TRUE)
  expect_output(print(r) , "Alkire-Foster measures")
})
