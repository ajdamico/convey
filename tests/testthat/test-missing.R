skip_on_cran()

m <- measures()

test_that("results are missing without na.rm = TRUE" , {
  for (k in names(small_prepared())) for (name in names(m)) {
    d <- small_prepared()[[k]]
    for (z in list(d , subset(d , age < 60))) {
      a <- m[[name]](~ ym , z)
      expect_true(all(is.na(coef(a))) && all(is.na(vcov(a))) && all(is.na(SE(a))) , info = paste(k , name))
    }
  }
})

test_that("na.rm = TRUE is the same as leaving the rows out of the full sample" , {
  for (k in names(small_prepared())) {
    raw <- small_designs()[[k]]
    known <- !is.na(small_data()$ym)
    if (has_replicates(raw)) raw <- raw[known ,] else raw$prob[!known] <- Inf
    hand <- convey_prep(raw)
    for (name in names(m)) for (dom in 1:2) {
      d <- small_prepared()[[k]]
      h <- hand
      if (dom == 2) {
        d <- subset(d , age < 60)
        h <- subset(h , age < 60)
      }
      info <- paste(k , name , dom)
      expect_warning(a <- m[[name]](~ ym , d , na.rm = TRUE) , NA)
      expect_finite(a , info = info)
      expect_same_estimates(a , m[[name]](~ y , h) , info = info)
    }
  }
})

test_that("incomes with missing values of the survey (py010n)" , {
  # full sample of eusilc, with the domain of the positive incomes
  f <- measures(abs = 10000 , rich.abs = 10000)
  f$geidec <- function(formula , design , ...) svygeidec(formula , subgroup = ~ rb090 , design , ...)
  f$jdivdec <- function(formula , design , ...) svyjdivdec(formula , subgroup = ~ rb090 , design , ...)
  for (design in list(linearized_design() , replicate_design())) {
    d <- subset(design , py010n > 0 | is.na(py010n))
    for (name in names(f)) {
      a <- f[[name]](~ py010n , d)
      expect_true(all(is.na(coef(a))) , info = name)
      expect_true(all(is.na(SE(a))) , info = name)
      b <- f[[name]](~ py010n , d , na.rm = TRUE)
      expect_false(anyNA(coef(b)) , info = name)
      expect_false(anyNA(SE(b)) , info = name)
    }
  }
})

test_that("incomes outside the domain do not matter" , {
  x <- small_data()
  # missing and negative outside the domain
  x$yo <- ifelse(x$age < 60 , x$y , ifelse(x$hsize > 2 , NA , -5))
  # zero outside the domain
  x$y0 <- ifelse(x$age < 60 , x$y , 0)
  for (d in list(small_design(x) , small_replicates(small_design(x)))) {
    d <- subset(convey_prep(d) , age < 60)
    for (name in names(m)[!is_relative_measure(names(m))]) {
      expect_warning(a <- m[[name]](~ yo , d) , NA)
      expect_same_estimates(a , m[[name]](~ y , d) , info = name)
    }
    if (!has_replicates(d))
      for (name in c("gei" , "atk" , "jdiv" , "geidec")) {
        a <- m[[name]](~ y0 , d , influence = TRUE , linearized = TRUE)
        expect_true(all(is.finite(attr(a , "influence"))) , info = name)
        expect_true(all(is.finite(attr(a , "linearized"))) , info = name)
      }
  }
})

test_that("an income that is missing only in some replicates" , {
  x <- small_data()
  x$y[7] <- NA
  d <- convey_prep(small_replicates(small_design(x)))
  for (name in c("arpr" , "poormed" , "rmpg" , "gini" , "gini.eurostat" , "qsr" , "lorenz"))
    expect_true(all(is.na(coef(m[[name]](~ y , d)))) , info = name)
})

test_that("missing incomes in database-backed designs" , {
  skip_if_not_installed("RSQLite")
  f <- measures(abs = 10000 , rich.abs = 10000)
  positive <- subset(linearized_design() , py010n > 0 | is.na(py010n))
  with_database("eusilc" , function(linearized , replicates) {
    d <- subset(linearized , py010n > 0 | is.na(py010n))
    for (name in setdiff(names(f) , c("geidec" , "jdivdec")))
      expect_same_estimates(f[[name]](~ py010n , d , na.rm = TRUE) , f[[name]](~ py010n , positive , na.rm = TRUE) , info = name)
  })
})
