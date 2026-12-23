# item 10: only the measures with a relative threshold need convey_prep()
skip_on_cran()

measures <- c(one_number() , decompositions())

test_that("measures of the domain work on any design" , {
  for (k in names(small_raw())) {
    raw <- small_raw()[[k]]
    ready <- small_ready()[[k]]
    for (name in names(measures)[!relative(names(measures))]) {
      a <- measures[[name]](~ y1 , raw)
      b <- measures[[name]](~ y1 , ready)
      expect_equal(coef(a) , coef(b) , tolerance = 1e-12 , info = paste(k , name))
      expect_equal(vcov(a) , vcov(b) , tolerance = 1e-10 , info = paste(k , name))

      a <- measures[[name]](~ y1 , subset(raw , db040 != "Tyrol"))
      b <- measures[[name]](~ y1 , subset(ready , db040 != "Tyrol"))
      expect_equal(coef(a) , coef(b) , tolerance = 1e-12 , info = paste(k , name , "domain"))
      expect_equal(vcov(a) , vcov(b) , tolerance = 1e-10 , info = paste(k , name , "domain"))
    }
  }
})

test_that("a relative threshold stops with an error that says why" , {
  for (k in names(small_raw()))
    for (name in names(measures)[relative(names(measures))])
      expect_error(
        measures[[name]](~ y1 , small_raw()[[k]]) ,
        "threshold estimated from the full sample.*convey_prep" ,
        info = paste(k , name)
      )
})

test_that("a threshold for each person does not need convey_prep()" , {
  for (k in names(small_raw())) {
    raw <- update(small_raw()[[k]] , z = ifelse(db040 == "Tyrol" , 12000 , 10000))
    a <- svyfgt(~ y1 , subset(raw , age > 30) , g = 0 , abs_thresh = ~ z)
    b <- svyfgt(~ y1 , subset(convey_prep(raw) , age > 30) , g = 0 , abs_thresh = ~ z)
    expect_equal(coef(a) , coef(b))
    expect_equal(vcov(a) , vcov(b))
  }
})
