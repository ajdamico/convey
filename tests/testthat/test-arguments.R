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
