skip_on_cran()

m <- measures()

test_that("rows of the linearized variables and of the influence functions" , {
  n <- nrow(small_data())
  outside <- small_data()$age >= 60
  for (k in names(small_prepared())) for (name in names(m)) {
    s <- subset(small_prepared()[[k]] , age < 60)
    info <- paste(k , name)
    a <- m[[name]](~ y , s , linearized = TRUE)
    lin <- attr(a , "linearized")
    expect_equal(nrow(lin) , n , info = info)
    expect_equal(as.integer(attr(a , "index")) , seq_len(n) , info = info)
    # only the part of a relative threshold is not zero outside the domain
    if (is_relative_measure(name)) expect_true(any(lin[outside ,] != 0) , info = info)
    else expect_true(all(lin[outside ,] == 0) , info = info)

    if (!has_replicates(s)) {
      influence <- attr(m[[name]](~ y , s , influence = TRUE) , "influence")
      full <- weights(small_prepared()[[k]] , "sampling")
      expect_same_scale(as.numeric(influence) , as.numeric(lin * full) , 1e-8 , info = info)
      v <- svyrecvar(influence , s$cluster , s$strata , s$fpc , postStrata = s$postStrata)
      expect_same_scale(as.vector(vcov(a)) , as.vector(v) , info = info)
    }
  }
})

test_that("replicates of the estimates" , {
  for (k in c("replicates" , "combined")) for (name in names(m)) {
    s <- subset(small_prepared()[[k]] , age < 60)
    a <- m[[name]](~ y , s , return.replicates = TRUE)
    info <- paste(k , name)
    expect_equal(NROW(a$replicates) , 20 , info = info)
    v <- svrVar(a$replicates , s$scale , s$rscales , mse = s$mse , coef = coef(a))
    expect_same_scale(as.vector(vcov(a)) , as.vector(v) , info = info)
  }
})

test_that("with mse = TRUE , the replicates are compared with the estimate , and not with their mean" , {
  spread <- function(q , center , d) crossprod(sweep(as.matrix(q) , 2 , center) * sqrt(d$scale * d$rscales))
  d <- subset(convey_prep(small_replicates(mse = TRUE)) , age < 60)
  for (name in names(m)) {
    a <- m[[name]](~ y , d , return.replicates = TRUE)
    q <- as.matrix(a$replicates)
    v <- spread(q , as.vector(coef(a)) , d)
    expect_same_scale(as.vector(vcov(a)) , as.vector(v) , info = name)
    # the two variances are different, so the comparison above can fail
    expect_gt(max(abs(v - spread(q , colMeans(q) , d))) / max(abs(v)) , 1e-6 , label = name)
  }
})

test_that("design effects of a domain" , {
  # compared with survey, without convey_prep(). the ones of the domain count only its rows.
  # with an absolute threshold, the comparison is with a sample of all the rows (see the page
  # linearized_variables)
  for (name in c("gini" , "gini.eurostat" , "isq" , "qsr" , "atk" , "gei" , "jdiv" , "fgt.abs" , "watts.abs"))
    for (deff in list(TRUE , "replace")) {
      a <- m[[name]](~ y , subset(small_prepared()$linearized , age < 60) , deff = deff , linearized = TRUE)
      d <- update(small_design() , z = as.vector(attr(a , "linearized")))
      if (!grepl("abs$" , name)) d <- subset(d , age < 60)
      b <- svytotal(~ z , d , deff = deff)
      expect_equal(as.numeric(deff(a)) , as.numeric(deff(b)) , info = paste(name , deff) , tolerance = 1e-6)
    }
})

test_that("design effects of the decompositions" , {
  # as above, the ones with a threshold are compared with a sample of all the rows
  dec <- c("geidec" , "jdivdec" , grep("^(fgtdec|wattsdec)" , names(m) , value = TRUE))
  expect_length(dec , 8)
  for (name in dec) for (deff in list(TRUE , "replace")) {
    a <- m[[name]](~ y , subset(small_prepared()$linearized , age < 60) , deff = deff , linearized = TRUE)
    lin <- attr(a , "linearized")
    for (i in seq_len(ncol(lin))) {
      d <- update(small_design() , z = lin[, i])
      if (name %in% c("geidec" , "jdivdec")) d <- subset(d , age < 60)
      b <- svytotal(~ z , d , deff = deff)
      expect_equal(attr(a , "deff")[i , i] , as.numeric(deff(b)) , info = paste(name , deff , i) , tolerance = 1e-6)
    }
  }
})

test_that("design effects are ratios to the variance of a simple random sample" , {
  d <- small_prepared()$linearized
  N <- sum(weights(d))
  n <- nrow(d)
  for (name in c("gini" , "gini.eurostat" , "isq" , "qsr" , "atk" , "gei" , "jdiv" , "fgt.abs" , "watts.abs")) {
    a <- m[[name]](~ y , d , deff = TRUE , linearized = TRUE)
    v <- svyvar(~ lin , update(small_design() , lin = as.vector(attr(a , "linearized"))))
    srs <- as.vector(v) * N ^ 2 / n * (1 - n / N)
    expect_equal(as.numeric(deff(a)) , as.numeric(vcov(a)) / srs , info = name , tolerance = 1e-6)
  }
})

test_that("design effects with weights that add up to less than the sample" , {
  x <- small_data()
  x$rb050 <- x$rb050 / 1e4
  expect_lt(sum(x$rb050) , nrow(x))
  d <- update(convey_prep(small_design(x)) , rate = 1 * (y <= 11000))
  for (s in list(d , subset(d , age < 60))) {
    expect_warning(a <- svyfgt(~ y , s , g = 0 , abs_thresh = 11000 , deff = TRUE) , "correctly scaled")
    expect_true(is.na(deff(a)))
    expect_true(is.finite(SE(a)))
    expect_no_warning(a <- svyfgt(~ y , s , g = 0 , abs_thresh = 11000 , deff = "replace"))
    expect_true(is.finite(deff(a)))
  }
  # it is the one of the survey package
  a <- svyfgt(~ y , d , g = 0 , abs_thresh = 11000 , deff = "replace")
  expect_equal(as.numeric(deff(a)) , as.numeric(deff(svymean(~ rate , d , deff = "replace"))))
  expect_true(is.na(suppressWarnings(deff(svymean(~ rate , d , deff = TRUE)))))
})
