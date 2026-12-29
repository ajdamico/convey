skip_on_cran()

lines <-
  list(
    abs = list(type_thresh = "abs" , abs_thresh = 12000) ,
    relq = list(type_thresh = "relq") ,
    relm = list(type_thresh = "relm")
  )
with_line <- function(fun , design , line , ... , formula = ~ y)
  do.call(fun , c(list(formula , quote(design)) , list(...) , line))
# full sample and one domain
domains <- function(design) list(full = design , domain = subset(design , age < 60))

test_that("a relative threshold comes from the full sample" , {
  x <- small_data()
  # incomes with ties at the median
  x$y <- round(x$y , -3) + 100
  for (d in list(small_design(x) , small_replicates(small_design(x)))) {
    d <- convey_prep(d)
    s <- subset(d , age < 60)
    z <- 0.6 * as.numeric(coef(svyiqalpha(~ y , d , alpha = 0.5)))
    a <- svyfgt(~ y , s , g = 1 , type_thresh = "relq" , thresh = TRUE)
    expect_equal(as.numeric(attr(a , "thresh")) , z)
    hand <- svymean(~ gap , update(s , gap = (z - y) / z * (y <= z)))
    expect_equal(as.numeric(coef(a)) , as.numeric(coef(hand)))
  }
})

test_that("one threshold for each person" , {
  skip_if_not_installed("RSQLite")
  x <- small_data()
  x$z <- ifelse(x$db040 %in% c("Tyrol" , "Vienna") , 15000 , 11000) + x$age
  x$zm <- ifelse(seq_len(nrow(x)) %% 50 == 0 , NA , 12000 + x$age)
  # the measures are means of these variables
  x$rate <- 1 * (x$y <= x$z)
  x$gap <- pmax(x$z - x$y , 0) / x$z
  x$loggap <- ifelse(x$y <= x$z , log(x$z / x$y) , 0)
  x$rich <- 1 * (x$y > x$z)
  x$gapm <- pmax(x$zm - x$y , 0) / x$zm
  text <- x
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
  designs <-
    lapply(list(
      linearized = small_design(x) ,
      poststratified = small_poststratified(small_design(x)) ,
      replicates = small_replicates(small_design(x)) ,
      database = database
    ) , convey_prep)

  for (k in names(designs)) {
    d <- designs[[k]]
    h <- if (k == "database") designs$linearized else d
    for (dom in names(domains(d))) {
      s <- domains(d)[[dom]]
      hs <- domains(h)[[dom]]
      info <- paste(k , dom)
      expect_same_estimates(svyfgt(~ y , s , g = 1 , abs_thresh = ~ z) , svymean(~ gap , hs) , info = info)
      expect_same_estimates(svyfgt(~ y , s , g = 0 , abs_thresh = ~ z) , svymean(~ rate , hs) , info = info)
      expect_same_estimates(svywatts(~ y , s , abs_thresh = ~ z) , svymean(~ loggap , hs) , info = info)
      expect_same_estimates(svyrich(~ y , s , type_measure = "FGTT1" , g = 0 , abs_thresh = ~ z) , svymean(~ rich , hs) , info = info)
      expect_same_estimates(svyfgt(~ y , s , g = 1 , abs_thresh = ~ zm , na.rm = TRUE) , svymean(~ gapm , hs , na.rm = TRUE) , info = info)
      expect_true(is.na(coef(svyfgt(~ y , s , g = 1 , abs_thresh = ~ zm))) , info = info)
      # a vector is the same as a variable
      expect_same_estimates(svyfgt(~ y , s , g = 1 , abs_thresh = x$z) , svyfgt(~ y , s , g = 1 , abs_thresh = ~ z) , info = info)
      dec <- svyfgtdec(~ y , s , g = 2 , abs_thresh = ~ z)
      expect_equal(as.numeric(coef(dec)[2:3]) , as.numeric(coef(svymean(~ rate + gap , hs))) , info = info)
      dec <- svywattsdec(~ y , s , abs_thresh = ~ z)
      expect_equal(as.numeric(coef(dec)[1:2]) , as.numeric(coef(svymean(~ loggap + rate , hs))) , info = info)
      expect_finite(dec , info = info)
      # all the components by hand, from the incomes of the poor divided by their thresholds
      b <- hs$variables
      u <- as.vector(weights(hs , "sampling")) * (b$y <= b$z)
      ratio <- b$y / b$z
      pgr <- -log(sum(u * ratio) / sum(u))
      theil <- log(sum(u * ratio) / sum(u)) - sum(u * log(ratio)) / sum(u)
      expect_equal(as.numeric(coef(dec)[3:4]) , c(pgr , theil) , info = info)
    }
    for (covmat in c(FALSE , TRUE)) {
      a <- svyby(~ y , ~ db040 , d , svyfgt , g = 1 , abs_thresh = ~ z , covmat = covmat)
      b <- svyby(~ gap , ~ db040 , h , svymean , covmat = covmat)
      expect_equal(as.numeric(coef(a)) , as.numeric(coef(b)) , info = k)
      expect_equal(as.numeric(SE(a)) , as.numeric(SE(b)) , info = k)
      if (covmat) expect_same_estimates(a , b , info = k)
    }
  }

  # a domain made with [ keeps the rows, so the thresholds are the ones of all of them
  s <- designs$replicates[which(x$age < 60) ,]
  a <- svyfgt(~ y , subset(designs$replicates , age < 60) , g = 1 , abs_thresh = ~ z)
  expect_same_estimates(svyfgt(~ y , s , g = 1 , abs_thresh = ~ z) , a)
  expect_same_estimates(svyfgt(~ y , s , g = 1 , abs_thresh = x$z) , a)
})

test_that("errors of abs_thresh" , {
  x <- small_data()
  x$z <- 12000
  x$text <- "a"
  d <- convey_prep(small_design(x))
  expect_error(svyfgt(~ y , d , g = 1 , abs_thresh = c(1 , 2)) , "one value for each row")
  expect_error(svyfgt(~ y , d , g = 1 , abs_thresh = 1:3) , "abs_thresh")
  expect_error(svyfgt(~ y , d , g = 1 , abs_thresh = ~ text) , "must be numeric")
  expect_error(svyfgt(~ y , d , g = 1 , abs_thresh = ~ z + y) , "one variable")
  expect_error(svyfgt(~ y , d , g = 1) , "must be specified")
  expect_error(svyfgt(~ y , d , g = 1 , abs_thresh = ~ nope) , "nope")
})

test_that("many people exactly at a relative threshold" , {
  x <- small_data()
  x$y <- pmax(round(x$y , -3) , 1000)
  d <- convey_prep(small_design(x))
  r <- convey_prep(small_replicates(small_design(x)))
  for (type in c("relq" , "relm")) {
    center <-
      if (type == "relq") as.numeric(coef(svyiqalpha(~ y , d , alpha = 0.5)))
      else sum(d$variables$y / d$prob) / sum(1 / d$prob)
    line <- list(type_thresh = type , percent = 11000 / center)
    z <- center * line$percent
    expect_gt(sum(x$y == z) , 20)

    # the same as people just below the threshold
    low <- update(d , y = ifelse(y == z , y * (1 - 1e-12) , y))
    for (i in 1:2) {
      for (g in 0:2) {
        a <- with_line(svyfgt , domains(d)[[i]] , line , g = g)
        b <- with_line(svyfgt , domains(low)[[i]] , line , g = g)
        expect_gt(as.numeric(SE(a)) , 0)
        expect_equal(as.numeric(coef(a)) , as.numeric(coef(b)))
        expect_equal(as.numeric(SE(a)) , as.numeric(SE(b)) , tolerance = 1e-6)
      }
      expect_finite(with_line(svyfgtdec , domains(d)[[i]] , line , g = 2))
      expect_finite(with_line(svywattsdec , domains(d)[[i]] , line))
      expect_true(is.finite(deff(with_line(svyfgt , domains(r)[[i]] , line , g = 0 , deff = TRUE))))
    }
    b <- do.call(svyby , c(list(~ y , ~ db040 , quote(d) , svyfgt , g = 0 , covmat = TRUE) , line))
    expect_finite(b)
  }
})

test_that("svyfgtdec in replicate designs has the standard errors of svyfgt" , {
  for (mse in c(FALSE , TRUE)) {
    d <- domains(convey_prep(small_replicates(mse = mse)))
    l <- domains(small_prepared()$linearized)
    for (type in names(lines)) for (dom in names(d)) for (g in 2:3) {
      info <- paste(mse , type , dom , g)
      a <- with_line(svyfgtdec , d[[dom]] , lines[[type]] , g = g , thresh = TRUE)
      expect_length(attr(a , "thresh") , 1)
      each <- lapply(c(g , 0 , 1) , function(j) with_line(svyfgt , d[[dom]] , lines[[type]] , g = j))
      expect_equal(as.numeric(coef(a))[1:3] , vapply(each , function(x) as.numeric(coef(x)) , 0) , info = info)
      expect_equal(as.numeric(SE(a))[1:3] , vapply(each , function(x) as.numeric(SE(x)) , 0) , info = info)
      b <- with_line(svyfgtdec , l[[dom]] , lines[[type]] , g = g , thresh = TRUE)
      expect_equal(coef(a) , coef(b) , info = info)
    }
  }
})

test_that("the linearized variables do not depend on the design" , {
  functions <-
    list(
      list(svyfgt , g = 0) , list(svyfgt , g = 1) , list(svyfgt , g = 2) ,
      list(svyfgtdec , g = 2) , list(svywatts) , list(svywattsdec) ,
      list(svyrich , type_measure = "Cha" , g = 1) ,
      list(svyrich , type_measure = "FGTT1" , g = 0) ,
      list(svyrich , type_measure = "FGTT1" , g = 0.5)
    )
  for (type in names(lines)) for (dom in 1:2) for (i in seq_along(functions)) {
    f <- function(design , ...)
      do.call(with_line , c(list(functions[[i]][[1]] , quote(design) , lines[[type]]) , functions[[i]][-1] , list(...)))
    l <- domains(small_prepared()$linearized)[[dom]]
    r <- domains(small_prepared()$replicates)[[dom]]
    info <- paste(type , dom , i)
    expect_same_scale(attr(f(l , linearized = TRUE) , "linearized") , attr(f(r , linearized = TRUE) , "linearized") , 1e-10 , info = info)
    if (!(i %in% c(4 , 6))) {
      # both use the variance of a simple random sample
      a <- f(l , deff = TRUE)
      b <- f(r , deff = TRUE)
      expect_equal(as.numeric(deff(a) / vcov(a)) , as.numeric(deff(b) / vcov(b)) , tolerance = 1e-8 , info = info)
    }
  }
})

test_that("the rich and the poor add up to one" , {
  for (k in c("linearized" , "poststratified" , "replicates")) for (dom in 1:2) for (type in names(lines)) {
    d <- domains(small_prepared()[[k]])[[dom]]
    line <- c(lines[[type]] , if (type != "abs") list(percent = 1.5))
    # the default bandwidth of svyrich() is not the one of svyfgt()
    a <- with_line(svyrich , d , line , type_measure = "FGTT1" , g = 0 , linearized = TRUE , deff = TRUE , bandwidth = "N")
    b <- with_line(svyfgt , d , line , g = 0 , linearized = TRUE , deff = TRUE)
    info <- paste(k , dom , type)
    expect_equal(as.numeric(coef(a)) + as.numeric(coef(b)) , 1 , info = info)
    expect_equal(as.numeric(SE(a)) , as.numeric(SE(b)) , info = info)
    expect_same_scale(as.numeric(attr(a , "linearized")) , -as.numeric(attr(b , "linearized")) , 1e-10 , info = info)
    expect_equal(as.numeric(deff(a)) , as.numeric(deff(b)) , info = info)
  }
})

test_that("thresholds that are missing for some people" , {
  x <- small_data()
  x$z <- ifelse(seq_len(nrow(x)) %% 50 == 0 , NA , 12000 + x$age)
  f <- list(
    fgt = function(d , ...) svyfgt(~ y , d , g = 1 , abs_thresh = ~ z , ...) ,
    watts = function(d , ...) svywatts(~ y , d , abs_thresh = ~ z , ...) ,
    rich = function(d , ...) svyrich(~ y , d , type_measure = "FGTT1" , g = 0 , abs_thresh = ~ z , ...) ,
    fgtdec = function(d , ...) svyfgtdec(~ y , d , g = 2 , abs_thresh = ~ z , ...) ,
    wattsdec = function(d , ...) svywattsdec(~ y , d , abs_thresh = ~ z , ...)
  )
  for (d in list(convey_prep(small_design(x)) , convey_prep(small_replicates(small_design(x))))) for (name in names(f)) {
    expect_same_estimates(f[[name]](d , na.rm = TRUE) , f[[name]](subset(d , !is.na(z))) , info = name)
    expect_true(all(is.na(coef(f[[name]](d)))) , info = name)
  }
})

test_that("nobody is below a relative threshold" , {
  for (d in small_prepared()[c("linearized" , "replicates")]) for (f in list(svypoormed , svyrmpg)) {
    expect_warning(a <- f(~ y , subset(d , y > 40000)) , "zero records in the set of poor people")
    expect_true(is.na(coef(a)))
    expect_true(is.na(SE(a)))
  }
})

test_that("the replicates of svywattsdec with one threshold for each person" , {
  x <- small_data()
  x$z <- 9000 + 100 * x$age
  d <- convey_prep(small_replicates(small_design(x)))
  a <- svywattsdec(~ y , d , abs_thresh = ~ z , return.replicates = TRUE)
  rw <- weights(d , "analysis")
  poor <- x$y <= x$z
  ratio <- (x$y / x$z)[poor]
  hand <- apply(rw[poor ,] , 2 , function(w) log(weighted.mean(ratio , w)) - weighted.mean(log(ratio) , w))
  expect_equal(as.numeric(a$replicates[, 4]) , as.numeric(hand))
  # the income divided by the threshold has the same components with a threshold of 1
  expect_same_estimates(a$mean , svywattsdec(~ I(y / z) , d , abs_thresh = 1))
})

test_that("thresholds that are zero or negative" , {
  x <- small_data()
  # a median below zero, a median of zero, and a threshold of zero for one person
  x$debt <- x$y - 25000
  x$zero <- ifelse(x$y < 25000 , 0 , x$y)
  x$z <- ifelse(seq_len(nrow(x)) == which(x$age >= 60)[1] , 0 , 9000)
  for (d in lapply(list(small_design(x) , small_replicates(small_design(x))) , convey_prep)) {
    ratios <- list(
      function(f , ...) svyfgt(f , d , g = 1 , ...) ,
      function(f , ...) svyfgt(f , d , g = 2 , ...) ,
      function(f , ...) svyfgtdec(f , d , g = 2 , ...) ,
      function(f , ...) svyrich(f , d , type_measure = "Cha" , g = 1 , ...) ,
      function(f , ...) svyrich(f , d , type_measure = "FGTT1" , g = 1 , ...) ,
      function(f , ...) suppressWarnings(svyrich(f , d , type_measure = "FGTT2" , g = 2 , ...)) ,
      function(f , ...) svywatts(f , d , ...) ,
      function(f , ...) svywattsdec(f , d , ...)
    )
    for (i in seq_along(ratios)) {
      for (z in list(-100 , 0 , ~ z)) expect_error(ratios[[i]](~ y , abs_thresh = z) , "only exists for positive thresholds" , info = i)
      if (i <= 6) for (f in list(~ debt , ~ zero))
        expect_error(ratios[[i]](f , type_thresh = "relq") , "only exists for positive thresholds" , info = i)
    }
    for (f in list(~ debt , ~ zero)) expect_error(svyrmpg(f , d) , "only exists for positive thresholds")
    # the thresholds of the people outside the domain do not count
    expect_finite(svyfgt(~ y , subset(d , age < 60) , g = 1 , abs_thresh = ~ z))
    expect_finite(svywatts(~ y , subset(d , age < 60) , abs_thresh = ~ z))

    # the proportions and the threshold exist, but a relative threshold gives a warning
    line <- 0.6 * as.numeric(coef(svyiqalpha(~ debt , d , alpha = 0.5)))
    expect_lt(line , 0)
    d <- update(d , below = 1 * (debt <= line) , above = 1 * (debt > line))
    expect_warning(a <- svyarpr(~ debt , d) , "relative threshold is")
    expect_equal(as.numeric(coef(a)) , as.numeric(coef(svymean(~ below , d))))
    expect_warning(a <- svyfgt(~ debt , d , g = 0 , type_thresh = "relq") , "relative threshold is")
    expect_equal(as.numeric(coef(a)) , as.numeric(coef(svymean(~ below , d))))
    expect_warning(a <- svyrich(~ debt , d , type_measure = "FGTT1" , g = 0 , type_thresh = "relq" , percent = 0.6) , "relative threshold is")
    expect_equal(as.numeric(coef(a)) , as.numeric(coef(svymean(~ above , d))))
    expect_warning(a <- svyarpt(~ debt , d) , "relative threshold is")
    expect_equal(as.numeric(coef(a)) , line)
    expect_warning(svypoormed(~ debt , d) , "relative threshold is")
    # an absolute threshold is what the user asked for
    expect_warning(a <- svyfgt(~ debt , d , g = 0 , abs_thresh = line) , NA)
    expect_same_estimates(a , svymean(~ below , d))
    expect_warning(svyrich(~ debt , d , type_measure = "FGTT1" , g = 0 , abs_thresh = line) , NA)
  }
})

test_that("replicates with a relative threshold that is not positive" , {
  # the median is 100 with the weights of the sample, and -10 in the first replicate
  x <- data.frame(y = c(-10 , -10 , 50 , 100 , 200 , 300) , w = 1)
  rw <- cbind(c(9 , 9 , 1 , 1 , 1 , 1) , c(1 , 1 , 1 , 1 , 1 , 2) , c(1 , 1 , 1 , 1 , 2 , 1))
  d <- convey_prep(svrepdesign(weights = ~ w , repweights = rw , data = x , type = "bootstrap" , combined.weights = TRUE))
  a <- svyfgt(~ y , d , g = 1 , type_thresh = "relq" , quantiles = 0.6 , return.replicates = TRUE)
  expect_identical(is.na(as.vector(a$replicates)) , c(TRUE , FALSE , FALSE))
  expect_true(is.na(SE(a$mean)))
  a <- svyrmpg(~ y , d , quantiles = 0.6 , return.replicates = TRUE)
  expect_identical(is.na(as.vector(a$replicates)) , c(TRUE , FALSE , FALSE))
  expect_false(is.na(SE(svyfgt(~ y , d , g = 0 , type_thresh = "relq" , quantiles = 0.6))))
})
