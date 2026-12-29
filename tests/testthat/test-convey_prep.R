skip_on_cran()

m <- measures()

test_that("the functions of survey work on the domains of convey" , {
  estimators <-
    list(
      mean = function(d) svymean(~ ym , d , na.rm = TRUE) ,
      total = function(d) svytotal(~ ym , d , na.rm = TRUE) ,
      quantile = function(d) svyquantile(~ ym , d , c(0.25 , 0.5) , na.rm = TRUE) ,
      by = function(d) svyby(~ ym , ~ rb090 , d , svymean , na.rm = TRUE , covmat = TRUE) ,
      # survey warns that the rows with a weight of zero are not used in the dispersion
      glm = function(d) suppressWarnings(svyglm(ym ~ age , d))
    )
  x <- small_designs()
  p <- small_prepared()
  for (k in names(p)) for (e in names(estimators)) {
    a <- estimators[[e]](subset(p[[k]] , age < 60))
    b <- estimators[[e]](subset(x[[k]] , age < 60))
    expect_same_estimates(a , b , 1e-8 , info = paste(k , e))
    expect_equal(as.numeric(unlist(SE(a))) , as.numeric(unlist(SE(b))) , info = paste(k , e))
    expect_same_estimates(estimators[[e]](p[[k]][small_data()$age < 60 ,]) , b , 1e-8 , info = paste(k , e))
  }
})

test_that("weights cannot change after convey_prep()" , {
  sex <- data.frame(rb090 = c("male" , "female") , Freq = c(3.2e5 , 3.6e5))
  age <- data.frame(ag = c("young" , "old") , Freq = c(3e5 , 3.8e5))
  calibrations <-
    list(
      postStratify = function(d) postStratify(d , ~ rb090 , sex) ,
      calibrate = function(d) calibrate(d , ~ rb090 , c(6.8e5 , 3.6e5)) ,
      rake = function(d) rake(d , list(~ rb090 , ~ ag) , list(sex , age)) ,
      trimWeights = function(d) trimWeights(d , upper = stats::quantile(weights(d , "sampling") , 0.9))
    )
  for (k in c("linearized" , "replicates")) for (cal in names(calibrations)) {
    after <- suppressWarnings(calibrations[[cal]](small_prepared()[[k]]))
    for (name in names(m))
      expect_error(m[[name]](~ y , after) , "convey_prep\\(\\) after the calibration|immediately after the calibration" , info = paste(k , cal , name))
    before <- convey_prep(suppressWarnings(calibrations[[cal]](small_designs()[[k]])))
    for (name in c("gini" , "gini.eurostat" , "arpr" , "fgt.relq"))
      expect_finite(m[[name]](~ y , before) , info = paste(k , cal , name))
  }
})

test_that("only the measures with a relative threshold need convey_prep()" , {
  needs <- c("arpt" , names(m)[is_relative_measure(names(m))])
  for (k in c("linearized" , "replicates")) for (name in names(m)) {
    info <- paste(k , name)
    if (name %in% needs)
      expect_error(m[[name]](~ y , small_designs()[[k]]) , "threshold estimated from the full sample.*convey_prep" , info = info)
    else
      expect_same_estimates(m[[name]](~ y , small_designs()[[k]]) , m[[name]](~ y , small_prepared()[[k]]) , info = info)
  }
})

test_that("a design without weights gives a warning of the survey package" , {
  data(api , package = "survey" , envir = environment())
  expect_warning(convey_prep(svydesign(id = ~ 1 , data = apistrat)))
})

test_that("rows by name, and replicate weights in rows with a weight of zero" , {
  x <- small_data()
  rownames(x) <- paste0("id" , seq_len(nrow(x)))
  d <- convey_prep(small_design(x))
  rows <- c(1:900 , 2000)
  for (name in c("gini" , "gini.eurostat"))
    expect_same_estimates(m[[name]](~ y , d[c(rownames(x)[rows] , "nobody") ,]) , m[[name]](~ y , d[rows ,]) , info = name)

  rw <- as.matrix(weights(small_replicates() , "analysis"))
  w <- replace(x$rb050 , 3 , 0)
  r <- svrepdesign(weights = w , repweights = rw , data = x , type = "bootstrap" , combined.weights = TRUE)
  expect_warning(a <- convey_prep(r) , "replicate weights are set to zero")
  rw[3 ,] <- 0
  b <- convey_prep(svrepdesign(weights = w , repweights = rw , data = x , type = "bootstrap" , combined.weights = TRUE))
  for (name in c("gini" , "gini.eurostat"))
    expect_same_estimates(m[[name]](~ y , a) , m[[name]](~ y , b) , info = name)
})
