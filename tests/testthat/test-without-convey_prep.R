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

test_that("the attribute index in data in another order" , {
  x <- small_data()
  x <- x[with_seed(8 , sample(nrow(x))) ,]
  # the names of the rows without convey_prep(), and the positions after it
  a <- svygini(~ y , small_design(x) , linearized = TRUE)
  expect_equal(attr(a , "index") , as.numeric(rownames(x)))
  b <- svygini(~ y , convey_prep(small_design(x)) , linearized = TRUE)
  expect_equal(attr(b , "index") , as.numeric(seq_len(nrow(x))))
  expect_equal(as.vector(attr(a , "linearized")) , as.vector(attr(b , "linearized")))
})

# a design where some rows have a sampling weight of zero, but not replicate weights of zero
zero_rows <- seq_len(300) %% 10 == 0
zero_weights <- with_seed(9 , matrix(rexp(300 * 10) , 300))
zero_design <- function(x , ...) {
  x$weight <- ifelse(zero_rows , 0 , 1)
  suppressWarnings(svrepdesign(data = x , weights = ~ weight , repweights = zero_weights , type = "bootstrap" , combined.weights = TRUE , ...))
}
# estimates with one set of replicate weights, from a linearized design with these weights
with_weights <- function(x , b) svydesign(ids = ~ 1 , weights = zero_weights[, b] , data = x)

test_that("rows with a sampling weight of zero that have replicate weights" , {
  x <- small_data()[1:300 ,]
  m <- c(one_number() , decompositions())
  m <- m[!relative(names(m))]
  sampled <- svydesign(ids = ~ 1 , weights = rep(1 , sum(!zero_rows)) , data = x[!zero_rows ,])
  for (compress in c(TRUE , FALSE)) {
    d <- zero_design(x , compress = compress)
    for (name in names(m)) {
      a <- m[[name]](~ y , d , return.replicates = TRUE)
      # the estimate does not use these rows, and the replicates do
      expect_equal(as.numeric(coef(a$mean)) , as.numeric(coef(m[[name]](~ y , sampled))) , tolerance = 1e-10 , info = name)
      z <- as.matrix(a$replicates)
      for (b in 1:2)
        expect_equal(as.numeric(z[b ,]) , as.numeric(coef(m[[name]](~ y , with_weights(x , b)))) , tolerance = 1e-10 , info = paste(name , b))
    }
  }
  # the mean of an indicator, in the survey package
  expect_equal(as.numeric(SE(icdf(~ y , d , 12000))) , as.numeric(SE(svymean(~ I(1 * (y <= 12000)) , d))))
  expect_equal(as.numeric(SE(svyfgt(~ y , d , g = 0 , abs_thresh = 12000))) , as.numeric(SE(svymean(~ I(1 * (y <= 12000)) , d))))
  # convey_prep() sets these replicate weights to zero, with a warning
  expect_warning(p <- convey_prep(d) , "set to zero")
  for (name in names(m)) {
    z <- as.matrix(m[[name]](~ y , p , return.replicates = TRUE)$replicates)
    hand <- m[[name]](~ y , subset(with_weights(x , 1) , !zero_rows))
    expect_equal(as.numeric(z[1 ,]) , as.numeric(coef(hand)) , tolerance = 1e-10 , info = name)
  }
})

test_that("missing or invalid values in rows with a sampling weight of zero" , {
  x <- small_data()[1:300 ,]
  x$some <- replace(x$y , which(zero_rows)[1:3] , NA)
  d <- zero_design(x)
  m <- c(one_number() , decompositions())
  m <- m[!relative(names(m))]
  for (name in names(m)) {
    # the estimate is known. without na.rm = TRUE , the replicates are not
    a <- suppressWarnings(m[[name]](~ some , d))
    expect_equal(as.numeric(coef(a)) , as.numeric(coef(m[[name]](~ y , d))) , info = name)
    expect_true(all(is.na(SE(a))) , info = name)
    z <- as.matrix(m[[name]](~ some , d , na.rm = TRUE , return.replicates = TRUE)$replicates)
    hand <- m[[name]](~ some , with_weights(x , 1) , na.rm = TRUE)
    expect_equal(as.numeric(z[1 ,]) , as.numeric(coef(hand)) , tolerance = 1e-10 , info = name)
  }
  # incomes of zero that only the replicates use
  d <- update(d , none = ifelse(zero_rows , 0 , y))
  for (name in c("atk" , "gei" , "jdiv" , "geidec" , "jdivdec" , "watts.abs" , "wattsdec.abs"))
    expect_error(m[[name]](~ none , d) , "strictly positive" , info = name)
  # a group that only the replicates have
  d <- update(d , group = factor(ifelse(zero_rows , "other" , as.character(ag))))
  for (f in list(svygeidec , svyjdivdec)) {
    a <- f(~ y , ~ group , d)
    expect_equal(as.numeric(coef(a)) , as.numeric(coef(f(~ y , ~ ag , d))))
    expect_true(all(is.finite(SE(a))))
  }
})
