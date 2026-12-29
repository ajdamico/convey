# designs of real surveys: calibrated weights, strata with one cluster, and databases
# with variables created by update()

skip_on_cran()

# measures that are means, with the variables that they are means of
with_means <- function(d)
  update(d ,
    poor = 1 * (2 * (y < 10000) + (school < "secondary") + nowater + (water != "pipe") >= 2) ,
    rate = 1 * (y <= 11000) ,
    gap = pmax(1 - y / 11000 , 0) ,
    loggap = ifelse(y <= 11000 , log(11000 / y) , 0) ,
    old = 1 * (ag == "old")
  )
md <- multidimensional(
  list(y = 10000 , school = "secondary" , nowater = TRUE , water = list(deprived = c("well" , "river"))) ,
  weights = c(2 , 1 , 1 , 1) , k = 2
)
measures <- list(
  poor = function(d) svyafc(md , d) ,
  rate = function(d) svyfgt(~ y , d , g = 0 , abs_thresh = 11000) ,
  gap = function(d) svyfgt(~ y , d , g = 1 , abs_thresh = 11000) ,
  loggap = function(d) svywatts(~ y , d , abs_thresh = 11000)
)

expect_means <- function(d , info) {
  old <- subset(d , ag == "old")
  for (v in names(measures)) {
    a <- measures[[v]](d)
    b <- svymean(stats::reformulate(v) , d)
    expect_equal(c(coef(a)[[1]] , SE(a)[[1]]) , c(coef(b)[[1]] , SE(b)[[1]]) , info = paste(info , v))
    a <- measures[[v]](old)
    b <- svymean(stats::reformulate(v) , old)
    expect_equal(c(coef(a)[[1]] , SE(a)[[1]]) , c(coef(b)[[1]] , SE(b)[[1]]) , info = paste(info , "domain" , v))
  }
  # the variance is the one of the total of the linearized variable
  for (estimator in c("osier" , "eurostat")) {
    a <- svygini(~ y , d , estimator = estimator , linearized = TRUE)
    b <- svytotal(as.numeric(attr(a , "linearized")) , d)
    expect_equal(SE(a)[[1]] , SE(b)[[1]] , info = paste(info , "gini" , estimator))
  }
  a <- svyafcdec(md , d , type = "censored")
  expect_equal(sum(coef(a) * c(2 , 1 , 1 , 1)) / 5 , coef(svyafc(md , d))[["M0"]] , info = paste(info , "censored"))
}

test_that("calibrated weights" , {
  d <- small_design(afc_data())
  income <- 6.8e5 * 21000
  sex <- data.frame(rb090 = c("male" , "female") , Freq = c(3.2e5 , 3.6e5))
  age <- data.frame(ag = c("young" , "old") , Freq = c(3e5 , 3.8e5))
  calibrated <- list(
    calibrate = calibrate(d , ~ rb090 + y , c(6.8e5 , 3.6e5 , income)) ,
    rake = rake(d , list(~ rb090 , ~ ag) , list(sex , age))
  )
  for (n in names(calibrated)) expect_means(with_means(convey_prep(calibrated[[n]])) , n)
  # the total of the income is known, so it has no variance
  total <- svytotal(~ y , convey_prep(calibrated$calibrate))
  expect_equal(c(coef(total)[[1]] / income , SE(total)[[1]] / income) , c(1 , 0))
})

test_that("strata with only one cluster" , {
  x <- afc_data()
  # one person in one of the strata
  x <- x[x$db040 != "Burgenland" | x$rb030 == x$rb030[x$db040 == "Burgenland"][1] ,]
  expect_equal(sum(x$db040 == "Burgenland") , 1)
  d <- with_means(convey_prep(small_design(x)))
  old <- options(survey.lonely.psu = "fail" , survey.adjust.domain.lonely = FALSE)
  on.exit(options(old))
  for (name in names(measures)) expect_error(measures[[name]](d) , "only one PSU" , info = name)
  se <- numeric()
  for (lonely in c("adjust" , "average" , "remove" , "certainty")) for (domain in c(FALSE , TRUE)) {
    options(survey.lonely.psu = lonely , survey.adjust.domain.lonely = domain)
    expect_means(d , paste(lonely , domain))
    se[lonely] <- SE(measures$gap(d))[[1]]
  }
  # the options do change the standard errors
  expect_equal(se[["remove"]] , se[["certainty"]])
  expect_equal(length(unique(signif(se , 8))) , 3)
})

test_that("strata with only one cluster, outside or inside a domain" , {
  x <- small_data()
  x <- x[x$db040 != "Burgenland" | x$rb030 == x$rb030[x$db040 == "Burgenland"][1] ,]
  # one person of another stratum, which has more
  x$first <- x$db040 != "Tyrol" | !duplicated(x$db040)
  d <- update(convey_prep(small_design(x)) , rate = 1 * (y <= 11000))
  domains <- list(
    outside = subset(d , db040 != "Burgenland") ,
    inside = subset(d , db040 != "Burgenland" & first)
  )
  m <- measures()
  relative <- is_relative_measure(names(m))
  old <- options(survey.lonely.psu = "fail" , survey.adjust.domain.lonely = FALSE)
  on.exit(options(old))
  for (k in names(domains)) {
    s <- domains[[k]]
    n <- which(weights(s) == 0)
    for (name in names(m)) {
      options(survey.lonely.psu = "fail" , survey.adjust.domain.lonely = FALSE)
      # the threshold of the full sample depends on the stratum with one person
      if (relative[match(name , names(m))]) {
        expect_error(m[[name]](~ y , s) , "only one PSU" , info = paste(k , name))
        next
      }
      for (lonely in c("fail" , "average" , "adjust")) for (domain in c(FALSE , TRUE)) {
        options(survey.lonely.psu = lonely , survey.adjust.domain.lonely = domain)
        # the survey package gives a warning about the stratum
        a <- without_warning(m[[name]](~ y , s , linearized = TRUE) , "only one PSU")
        z <- as.matrix(attr(a , "linearized"))
        # the domain, as the survey package has it
        b <- without_warning(svytotal(z[-n , , drop = FALSE] , s[, , drop = TRUE]) , "only one PSU")
        expect_same_scale(unname(vcov(a)) , unname(vcov(b)) , info = paste(k , name , lonely , domain))
      }
    }
    se <- function(adjust) {
      options(survey.lonely.psu = "average" , survey.adjust.domain.lonely = adjust)
      a <- SE(svyfgt(~ y , s , g = 0 , abs_thresh = 11000))[[1]]
      expect_equal(a , SE(svymean(~ rate , s))[[1]] , info = k)
      a
    }
    # this option is only for strata with one cluster in the domain
    expect_equal(isTRUE(all.equal(se(FALSE) , se(TRUE))) , k == "outside")
  }
})

test_that("joint probabilities of designs with unequal probabilities (pps)" , {
  # a stratified sample without replacement, with the joint probabilities by hand
  x <- small_data()
  x <- x[x$db040 %in% c("Tyrol" , "Styria" , "Vienna") ,]
  x <- x[order(x$db040) ,][1:240 ,]
  x$h <- rep(1:3 , c(40 , 80 , 120))
  x$g <- rep(c("a" , "b" , "b") , 80)
  n <- c(40 , 80 , 120)[x$h]
  x$size <- c(100 , 400 , 1000)[x$h]
  x$p <- n / x$size
  joint <- outer(x$p , x$p)
  same <- outer(x$h , x$h , "==")
  joint[same] <- (x$p * (n - 1) / (x$size - 1))[row(joint)[same]]
  diag(joint) <- x$p
  usual <- convey_prep(svydesign(~ 1 , strata = ~ h , fpc = ~ size , data = x))
  m <- measures()
  for (variance in c("HT" , "YG")) {
    d <- convey_prep(svydesign(~ 1 , fpc = ~ p , pps = ppsmat(joint) , variance = variance , data = x))
    for (name in names(m)) {
      info <- paste(variance , name)
      expect_same_estimates(m[[name]](~ y , d) , m[[name]](~ y , usual) , info = info)
      expect_same_estimates(m[[name]](~ y , subset(d , g == "b")) , m[[name]](~ y , subset(usual , g == "b")) , info = info)
      by <- lapply(list(d , usual) , function(z) svyby(~ y , ~ g , z , m[[name]] , covmat = TRUE))
      expect_same_scale(unname(vcov(by[[1]])) , unname(vcov(by[[2]])) , info = info)
    }
    expect_equal(as.numeric(SE(icdf(~ y , d , 15000))) , as.numeric(SE(icdf(~ y , usual , 15000))))
    # also without convey_prep()
    plain <- svydesign(~ 1 , fpc = ~ p , pps = ppsmat(joint) , variance = variance , data = x)
    expect_same_estimates(svygini(~ y , subset(plain , g == "b")) , svygini(~ y , subset(usual , g == "b")))
  }
  # calibrated weights
  total <- c(sum(x$size[c(1 , 41 , 121)]) , 5e4)
  calibrated <- lapply(list(plain , svydesign(~ 1 , strata = ~ h , fpc = ~ size , data = x)) , function(z)
    convey_prep(calibrate(z , ~ age , total)))
  z <- attr(svygini(~ y , calibrated[[1]] , linearized = TRUE) , "linearized")
  expect_equal(SE(svygini(~ y , calibrated[[1]]))[[1]] , SE(svytotal(as.matrix(z) , calibrated[[1]]))[[1]])
  expect_same_estimates(svygini(~ y , calibrated[[1]]) , svygini(~ y , calibrated[[2]]))
})

test_that("domains of designs with joint probabilities (pps)" , {
  data(election , package = "survey" , envir = environment())
  x <- election_pps
  x$y <- 100 * x$Bush / x$votes + 1
  x$g <- rep(c("a" , "b") , 20)
  # a variable with the name of an object that `[` uses
  x$outside <- x$g == "b"
  designs <- list(
    overton = svydesign(~ 1 , fpc = ~ p , data = x , pps = "overton") ,
    HR = svydesign(~ 1 , fpc = ~ p , data = x , pps = HR(sum(x$p^2) / 40)) ,
    ppsmat = svydesign(~ 1 , fpc = ~ p , data = x , pps = ppsmat(election_jointprob)) ,
    YG = svydesign(~ 1 , fpc = ~ p , data = x , pps = ppsmat(election_jointprob) , variance = "YG") ,
    poisson = svydesign(~ 1 , fpc = ~ p , data = x , pps = poisson_sampling(x$p))
  )
  for (k in names(designs)) {
    plain <- designs[[k]]
    d <- convey_prep(plain)
    # the functions of the survey package, with and without convey_prep()
    for (FUN in list(svymean , svytotal)) {
      a <- FUN(~ y , subset(d , g == "a"))
      b <- FUN(~ y , subset(plain , g == "a"))
      expect_equal(coef(a) , coef(b) , info = k)
      expect_equal(SE(a) , SE(b) , info = k)
      expect_equal(vcov(FUN(~ y , d[x$g == "a" ,])) , vcov(b) , info = k)
    }
    # the poverty rate is a mean
    d <- update(d , poor = 1 * (y <= 60))
    a <- svyfgt(~ y , subset(d , g == "a") , g = 0 , abs_thresh = 60)
    b <- svymean(~ poor , subset(d , g == "a"))
    expect_equal(coef(a)[[1]] , coef(b)[[1]] , info = k)
    expect_equal(SE(a)[[1]] , SE(b)[[1]] , info = k)
    by <- svyby(~ y , ~ g , d , svyfgt , g = 0 , abs_thresh = 60)
    expect_equal(SE(by)[[1]] , SE(b)[[1]] , info = k)
  }
})

test_that("designs with two phases are not supported" , {
  x <- small_data()[1:300 ,]
  x$second <- rep(c(TRUE , TRUE , FALSE) , 100)
  for (method in c("simple" , "approx" , "full")) {
    d <- twophase(id = list(~ 1 , ~ 1) , strata = list(NULL , ~ rb090) , subset = ~ second , data = x , method = method)
    expect_error(convey_prep(d) , "two or more phases are not supported")
    expect_error(svygini(~ y , d) , "two or more phases are not supported")
  }
})

test_that("variables created by update() in databases" , {
  skip_if_not_installed("RSQLite")
  x <- small_data()
  text <- x[c("rb030" , "db040" , "rb050" , "y" , "age" , "rb090" , "ag")]
  for (v in c("db040" , "rb090" , "ag")) text[[v]] <- as.character(text[[v]])
  file <- tempfile(fileext = ".db")
  con <- DBI::dbConnect(RSQLite::SQLite() , file)
  DBI::dbWriteTable(con , "small" , text)
  DBI::dbDisconnect(con)
  database <- svydesign(~ rb030 , strata = ~ db040 , weights = ~ rb050 , data = "small" , dbname = file , dbtype = "SQLite")
  on.exit({
    close(database)
    unlink(file)
  })
  # a new variable that uses another one, and one that replaces a column of the table
  change <- function(d) update(update(d , y2 = y * 1.5 + 100) , y3 = y2 * 2 , ag = ifelse(age >= 50 , "old" , "young"))
  cases <- list(
    before = function(d) convey_prep(change(d)) ,
    after = function(d) change(convey_prep(d)) ,
    domain = function(d) change(subset(convey_prep(d) , age > 20)) ,
    selection = function(d) subset(convey_prep(change(d)) , y2 > 10000)
  )
  m <- c(one_number() , decompositions())
  for (k in names(cases)) {
    a <- cases[[k]](database)
    b <- cases[[k]](small_design(x))
    for (name in setdiff(names(m) , if (k == "selection") c("fgtdec.abs" , "wattsdec.abs")))
      expect_same_estimates(m[[name]](~ y3 , a) , m[[name]](~ y3 , b) , info = paste(k , name))
    for (estimator in c("osier" , "eurostat")) {
      by.a <- svyby(~ y3 , ~ ag , a , svygini , estimator = estimator , covmat = TRUE)
      by.b <- svyby(~ y3 , ~ ag , b , svygini , estimator = estimator , covmat = TRUE)
      expect_equal(as.numeric(coef(by.a)) , as.numeric(coef(by.b)) , info = paste(k , estimator))
      expect_same_scale(unname(vcov(by.a)) , unname(vcov(by.b)) , info = paste(k , estimator))
    }
  }
})

test_that("negative weights of a calibration count" , {
  x <- small_data()[1:400 ,]
  x$one <- nrow(x) / 40
  # the total of the ages is much larger than the one of the sample
  d <- calibrate(svydesign(ids = ~ 1 , weights = ~ one , data = x) , ~ age , c(sum(x$one) , 1.6 * sum(x$one * x$age)))
  w <- weights(d)
  expect_gt(sum(w < 0) , 10)
  d <- convey_prep(d)
  people <- c(which.min(w) , which.max(w) , which(w < 0)[2:4] , 1:3)
  functions <-
    list(
      gini = list(svygini , function(y , w) convey:::CalcGini(y , w)) ,
      eurostat = list(function(...) svygini(... , estimator = "eurostat") , function(y , w) sum(outer(w , w) * abs(outer(y , y , "-"))) / (2 * sum(w) * sum(w * y))) ,
      jdiv = list(svyjdiv , function(y , w) sum(w * (y * sum(w) / sum(w * y) - 1) * log(y)) / sum(w)) ,
      gei = list(svygei , function(y , w) sum(w * y * log(y)) / sum(w * y) - log(sum(w * y) / sum(w))) ,
      atk = list(svyatk , function(y , w) 1 - exp(sum(w * log(y)) / sum(w)) * sum(w) / sum(w * y))
    )
  for (name in names(functions)) {
    a <- functions[[name]][[1]](~ y , d , linearized = TRUE)
    value <- functions[[name]][[2]]
    expect_equal(coef(a)[[1]] , value(x$y , w) , tolerance = 1e-10 , info = name)
    lin <- as.vector(attr(a , "linearized"))
    slope <- vapply(people , function(k) {
      change <- replace(numeric(400) , k , 1e-3)
      (value(x$y , w + change) - value(x$y , w - change)) / 2e-3
    } , 0)
    expect_lt(max(abs(slope - lin[people])) / max(abs(lin)) , 1e-7 , label = name)
  }
  # all the weights count in the default estimator of the gini index
  o <- order(x$y)
  expect_equal(coef(svygini(~ y , d))[[1]] , sum((2 * cumsum(w[o]) - 1) * w[o] * x$y[o]) / (sum(w) * sum(w * x$y)) - 1)
  parts <- lapply(0:1 , function(e) attr(svygei(~ y , d , epsilon = e , linearized = TRUE) , "linearized"))
  expect_same_scale(attr(svyjdiv(~ y , d , linearized = TRUE) , "linearized") , parts[[1]] + parts[[2]])
  # an income of zero with a negative weight is not valid either
  e <- update(d , y = ifelse(seq_along(y) == which.min(w) , 0 , y))
  expect_error(svywatts(~ y , e , abs_thresh = 10000) , "strictly positive")
})

test_that("replicate-weighted designs with missing weights" , {
  x <- small_data()[1:200 ,]
  x$w <- replace(x$rb050 , 10 , NA)
  rw <- with_seed(1 , matrix(rpois(200 * 20 , 1) , 200))
  as.design <- function(weights , ...)
    suppressWarnings(svrepdesign(weights = weights , repweights = rw , data = x , type = "bootstrap" , ...))
  # survey leaves out the weight and not the row. it stops if the weights are a vector
  for (combined in c(FALSE , TRUE)) {
    d <- as.design(~ w , combined.weights = combined)
    expect_length(weights(d , "sampling") , nrow(x) - 1)
    expect_error(convey_prep(d) , "are missing")
    expect_error(svygini(~ y , d) , "are missing")
  }
  expect_error(convey_prep(as.design(~ rb050 , combined.weights = FALSE)) , NA)
})

test_that("replicate factors that change with the stratum" , {
  # strata with different numbers of clusters
  x <- small_data()
  x <- x[x$rb030 %in% unique(x$rb030)[1:150] ,]
  x$stratum <- rep(1:3 , c(20 , 50 , 80))[match(x$rb030 , unique(x$rb030))]
  x$rate <- 1 * (x$y <= 11000)
  raw <- as.svrepdesign(svydesign(ids = ~ rb030 , strata = ~ stratum , weights = ~ rb050 , data = x) , type = "JKn")
  expect_gt(length(unique(raw$rscales)) , 1)
  d <- convey_prep(raw)
  for (young in c(FALSE , TRUE)) {
    a <- if (young) subset(d , age < 40) else d
    b <- if (young) subset(raw , age < 40) else raw
    expect_same_estimates(svyfgt(~ y , a , g = 0 , abs_thresh = 11000) , svymean(~ rate , b))
    z <- update(b , gap = pmax(1 - y / 11000 , 0))
    expect_same_estimates(svyfgt(~ y , a , g = 1 , abs_thresh = 11000) , svymean(~ gap , z))
  }
})

test_that("people with a missing condition are outside the domain" , {
  x <- small_data()
  x$rate <- 1 * (x$y <= 11000)
  x$agem <- replace(x$age , seq(1 , nrow(x) , 7) , NA)
  for (raw in list(small_design(x) , small_replicates(small_design(x)))) {
    d <- convey_prep(raw)
    b <- svymean(~ rate , subset(raw , agem < 60))
    expect_same_estimates(svyfgt(~ y , subset(d , agem < 60) , g = 0 , abs_thresh = 11000) , b)
    expect_same_estimates(svyfgt(~ y , d[x$agem < 60 ,] , g = 0 , abs_thresh = 11000) , b)
  }
})
