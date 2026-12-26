# only the measures with a relative threshold need convey_prep()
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

test_that("the linearized variables of a domain have the positions of its rows" , {
  x <- small_data()
  raw <- small_design(x)
  rows <- which(x$age > 40)
  m <- c(one_number() , decompositions())
  for (name in names(m)[!relative(names(m))]) {
    a <- m[[name]](~ y , subset(raw , age > 40) , linearized = TRUE)
    b <- m[[name]](~ y , subset(convey_prep(raw) , age > 40) , linearized = TRUE)
    # without convey_prep() the other rows are not there, and with it they are zero
    expect_equal(attr(a , "index") , as.numeric(rows) , info = name)
    expect_equal(attr(b , "index") , as.numeric(seq_len(nrow(x))) , info = name)
    expect_equal(as.vector(as.matrix(attr(a , "linearized"))) , as.vector(as.matrix(attr(b , "linearized"))[rows ,]) , info = name)
  }
})

test_that("rows with text as names" , {
  x <- small_data()
  rownames(x) <- paste0("id" , seq_len(nrow(x)))
  d <- small_design(x)
  m <- c(one_number() , decompositions())
  for (name in names(m)[!relative(names(m))]) {
    expect_silent(a <- m[[name]](~ y , d , linearized = TRUE))
    expect_equal(attr(a , "index") , as.numeric(seq_len(nrow(x))) , info = name)
  }
})
