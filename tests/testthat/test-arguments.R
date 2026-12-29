skip_on_cran()

d <- small_prepared()$linearized

test_that("only one income variable in the decompositions" , {
  for (name in c("geidec" , "jdivdec" , grep("dec[.]" , names(measures()) , value = TRUE)))
    expect_error(measures()[[name]](~ y + ym , d) , "one variable" , info = name)
})

test_that("arguments out of range" , {
  expect_error(svyatk(~ y , d , epsilon = 0) , "epsilon= must be positive")
  expect_error(svyqsr(~ y , d , alpha = 0.1) , "no argument alpha=")
  for (z in small_prepared()[c("linearized" , "replicates")]) {
    expect_error(svyqsr(~ y , z , 0.6) , "alpha1= cannot be larger than alpha2=")
    expect_error(svyqsr(~ y , z , alpha1 = 0.9) , "alpha1= cannot be larger than alpha2=")
    for (wrong in list(0 , 1 , -0.1 , NA , "a" , c(0.1 , 0.2))) {
      expect_error(svyqsr(~ y , z , alpha1 = wrong) , "between 0 and 1")
      expect_error(svyqsr(~ y , z , alpha2 = wrong) , "between 0 and 1")
    }
  }
  expect_error(svyfgt(~ y , d , abs_thresh = 9000) , "g= parameter must be specified")
  expect_error(svyfgt(~ y , d , g = -1 , abs_thresh = 9000) , "g= must be an integer")
  expect_error(svyfgt(~ y , d , g = 1.5 , abs_thresh = 9000) , "g= must be an integer")
  expect_error(svyfgtdec(~ y , d , abs_thresh = 9000) , "g= parameter must be specified")
  expect_error(svyfgtdec(~ y , d , g = 1 , abs_thresh = 9000) , "g >= 2 only")
  expect_error(svyrich(~ y , d , type_measure = "Cha" , abs_thresh = 9000) , "g= parameter must be specified")
  expect_error(svyrich(~ y , d , g = 1 , abs_thresh = 9000) , "type_measure= parameter must be specified")
  expect_error(svyrich(~ y , d , g = 1 , type_measure = "other" , abs_thresh = 9000) , "type_measure= must be")
  expect_error(svyrich(~ y , d , g = -1 , type_measure = "Cha" , abs_thresh = 9000) , "g > 0 only")
  expect_error(svyrich(~ y , d , g = 0 , type_measure = "Cha" , abs_thresh = 9000) , "g > 0 only")
  expect_error(svyrich(~ y , d , g = 2 , type_measure = "FGTT1" , abs_thresh = 9000) , "0 <= g <= 1 only")
  expect_error(svyrich(~ y , d , g = 1 , type_measure = "FGTT2" , abs_thresh = 9000) , "g > 1 only")
})

test_that("unknown types of threshold" , {
  expect_error(svyfgt(~ y , d , g = 1 , type_thresh = "other") , "type_thresh= must be")
  expect_error(svyfgtdec(~ y , d , g = 2 , type_thresh = "other") , "type_thresh= must be")
  expect_error(svywatts(~ y , d , type_thresh = "other") , "type_thresh= must be")
  expect_error(svywattsdec(~ y , d , type_thresh = "other") , "type_thresh= must be")
  expect_error(svyrich(~ y , d , g = 1 , type_measure = "Cha" , type_thresh = "other") , "type_thresh= must be")
})

test_that("measures that need positive incomes" , {
  for (z in small_prepared()[c("linearized" , "replicates")]) {
    z <- update(z , y0 = ifelse(seq_along(y) == 1 , 0 , y))
    for (name in c("jdivdec" , "watts.abs"))
      expect_error(measures()[[name]](~ y0 , z) , "positive" , info = name)
    for (f in list(svyatk , svygei , svyjdiv))
      expect_error(f(~ y0 , z) , "strictly positive")
  }
})

test_that("domains without people in a group of age" , {
  for (d in lapply(small_designs()[c("linearized" , "replicates")] , convey_prep)) {
    expect_error(svyrmir(~ y , subset(d , age < 50) , age = ~ age , agelim = 50) , "set of elderly people")
    expect_error(svyrmir(~ y , subset(d , age >= 50) , age = ~ age , agelim = 50) , "set of non-elderly people")
    # there are old people, but their incomes are missing
    e <- update(d , y.young = ifelse(age < 50 , y , NA))
    expect_error(svyrmir(~ y.young , e , age = ~ age , agelim = 50 , na.rm = TRUE) , "set of elderly people")
    expect_true(is.na(coef(svyrmir(~ y.young , e , age = ~ age , agelim = 50))))
  }
})

# version 1.0.1 has return.replicates after thresh, so a call can give it by its position
test_that("return.replicates of the decompositions keeps its position" , {
  z <- small_prepared()$replicates
  results <- list(
    fgtdec = svyfgtdec(~ y , z , g = 2 , "abs" , 9000 , .6 , .5 , FALSE , FALSE , TRUE) ,
    wattsdec = svywattsdec(~ y , z , "abs" , 9000 , .6 , .5 , FALSE , FALSE , TRUE)
  )
  for (name in names(results)) {
    expect_true(is.matrix(results[[name]]$replicates) , info = name)
    expect_null(attr(results[[name]] , "linearized") , info = name)
  }
})

test_that("arguments given by position" , {
  for (d in small_prepared()[c("linearized" , "replicates")]) {
    expect_same_estimates(svyfgt(~ y , d , 1 , "abs" , 9000) , svyfgt(~ y , d , g = 1 , abs_thresh = 9000))
    expect_same_estimates(svyfgtdec(~ y , d , 2 , abs_thresh = 9000) , svyfgtdec(~ y , d , g = 2 , abs_thresh = 9000))
    expect_same_estimates(svyrich(~ y , d , "Cha" , 1 , abs_thresh = 25000) , svyrich(~ y , d , g = 1 , type_measure = "Cha" , abs_thresh = 25000))
    expect_same_estimates(svyrich(~ y , d , 1 , type_measure = "Cha" , abs_thresh = 25000) , svyrich(~ y , d , g = 1 , type_measure = "Cha" , abs_thresh = 25000))
    expect_same_estimates(svywatts(~ y , d , "abs" , 9000) , svywatts(~ y , d , abs_thresh = 9000))
    # and they are checked too
    expect_error(svyfgt(~ y , d , 1.5 , abs_thresh = 9000) , "g= must be an integer")
    expect_error(svyfgtdec(~ y , d , 1 , abs_thresh = 9000) , "g >= 2 only")
    expect_error(svyrich(~ y , d , "Cha" , 0 , abs_thresh = 9000) , "g > 0 only")
    expect_error(svyrich(~ y , d , "other" , 1 , abs_thresh = 9000) , "type_measure= must be")
    for (f in list(svywatts , svywattsdec)) expect_error(f(~ y , d , "other") , "type_thresh= must be")
    expect_error(svyfgtdec(~ y , d , 2 , "other") , "type_thresh= must be")
  }
})

test_that("orders of quantiles and percentages" , {
  quantiles <- list(
    arpt = svyarpt , arpr = svyarpr , poormed = svypoormed , rmpg = svyrmpg ,
    rmir = function(...) svyrmir(... , age = ~ age) ,
    fgt = function(...) svyfgt(... , g = 0 , type_thresh = "relq") ,
    fgtdec = function(...) svyfgtdec(... , g = 2 , type_thresh = "relq") ,
    watts = function(...) svywatts(... , type_thresh = "relq") ,
    wattsdec = function(...) svywattsdec(... , type_thresh = "relq") ,
    rich = function(...) svyrich(... , type_measure = "Cha" , g = 1 , type_thresh = "relq")
  )
  for (d in small_prepared()[c("linearized" , "replicates")]) {
    for (wrong in list(20 , -1 , 1.01 , NA , "a" , c(0.2 , 0.5) , numeric(0))) {
      for (f in list(svyiqalpha , svyisq)) expect_error(f(~ y , d , alpha = wrong) , "alpha= must be one number between 0 and 1")
      for (name in names(quantiles))
        expect_error(quantiles[[name]](~ y , d , quantiles = wrong) , "quantiles= must be one number between 0 and 1" , info = name)
    }
    for (wrong in list(-1 , 0 , Inf , NA , "a" , c(0.5 , 0.6)))
      for (name in setdiff(names(quantiles) , "rmir"))
        expect_error(quantiles[[name]](~ y , d , percent = wrong) , "percent= must be one positive number" , info = name)
    expect_error(svyfgt(~ y , d , g = 0 , type_thresh = "relm" , percent = -1) , "percent= must be one positive number")
    # 0 and 1 are the lowest and the highest income, and 200% of the median is valid
    expect_equal(as.numeric(coef(svyiqalpha(~ y , d , alpha = 0))) , min(small_data()$y))
    expect_equal(as.numeric(coef(svyiqalpha(~ y , d , alpha = 1))) , max(small_data()$y))
    expect_finite(svyrich(~ y , d , type_measure = "Cha" , g = 1 , type_thresh = "relq" , percent = 2))
    # they are not used with an absolute threshold
    expect_finite(svyfgt(~ y , d , g = 0 , abs_thresh = 9000 , percent = NULL))
  }
})

test_that("arguments that must be one number" , {
  for (d in small_prepared()[c("linearized" , "replicates")]) for (wrong in list(c(1 , 2) , "1" , NULL)) {
    expect_error(svyfgt(~ y , d , g = wrong , abs_thresh = 9000) , "g= ")
    expect_error(svyfgtdec(~ y , d , g = wrong , abs_thresh = 9000) , "g= ")
    expect_error(svyrich(~ y , d , g = wrong , type_measure = "Cha" , abs_thresh = 9000) , "g= ")
    expect_error(svyrmir(~ y , d , age = ~ age , agelim = wrong) , "agelim= must be one number")
  }
  for (f in list(svyfgt , svyfgtdec)) expect_error(f(~ y , d , g = NA_real_ , abs_thresh = 9000) , "g")
  expect_error(svyrich(~ y , d , g = NA_real_ , type_measure = "Cha" , abs_thresh = 9000) , "g= cannot be missing")
})

test_that("variables that are not numbers" , {
  for (d in small_prepared()[c("linearized" , "replicates")]) {
    for (name in names(measures())) for (f in list(~ ag , ~ as.character(rb090)))
      expect_error(measures()[[name]](f , d) , "is not numeric" , info = name)
    expect_error(svyrmir(~ y , d , age = ~ ag) , "age= must have numeric variables")
    for (f in list(densfun , icdf)) expect_error(f(~ ag , d , 1) , "is not numeric")
    # logical variables are 0 and 1
    expect_same_estimates(svygini(~ I(y > 15000) , d) , svygini(~ I(1 * (y > 15000)) , d))
  }
})
