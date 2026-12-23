# item 11: several variables in formula
skip_on_cran()

test_that("each estimate is the one of the call with one variable" , {
  for (k in names(small_ready())) {
    for (d in list(small_ready()[[k]] , subset(small_ready()[[k]] , age < 60))) {
      for (name in names(one_number())) {
        f <- one_number()[[name]]
        both <- f(~ y1 + y2 , d)
        one <- list(f(~ y1 , d) , f(~ y2 , d))
        info <- paste(k , name)
        expect_named(coef(both) , c("y1" , "y2") , info = info)
        expect_equal(as.numeric(coef(both)) , sapply(one , function(a) as.numeric(coef(a))) , tolerance = 1e-12 , info = info)
        expect_equal(as.numeric(SE(both)) , sapply(one , function(a) as.numeric(SE(a))) , tolerance = 1e-10 , info = info)
      }
    }
  }
})

test_that("the standard error of a difference is the one of the difference of the linearized variables" , {
  d <- subset(small_ready()$linearized , age < 60)
  for (name in names(one_number())) {
    a <- one_number()[[name]](~ y1 + y2 , d , influence = TRUE)
    z <- attr(a , "influence")
    expect_equal(ncol(z) , 2)
    by.hand <- survey::svyrecvar(z[, 1] - z[, 2] , d$cluster , d$strata , d$fpc , postStrata = d$postStrata)
    difference <- svycontrast(a , c(y1 = 1 , y2 = -1))
    expect_equal(as.numeric(coef(difference)) , as.numeric(coef(a)[1] - coef(a)[2]) , info = name)
    expect_equal(as.numeric(vcov(difference)) , as.numeric(by.hand) , info = name)
  }
})

test_that("the standard error of a difference is the one of the difference of the replicates" , {
  d <- small_ready()$replicates
  for (name in names(one_number())) {
    a <- one_number()[[name]](~ y1 + y2 , d , return.replicates = TRUE)
    b <- one_number()[[name]](~ y1 + y2 , d)
    qq <- a$replicates
    expect_equal(dim(qq) , c(30 , 2) , ignore_attr = TRUE , info = name)
    by.hand <-
      survey::svrVar(qq[, 1] - qq[, 2] , d$scale , d$rscales , mse = d$mse , coef = coef(b)[1] - coef(b)[2])
    expect_equal(as.numeric(vcov(svycontrast(b , c(y1 = 1 , y2 = -1)))) , as.numeric(by.hand) , info = name)
  }
})

test_that("each variable drops its own missing values" , {
  for (d in small_ready()) {
    d <- update(d , y1 = ifelse(age < 5 , NA , y1) , y2 = ifelse(age > 80 , NA , y2))
    for (name in c("gini" , "arpr" , "fgt.relm" , "fgt.abs" , "gpg" , "rmir" , "qsr")) {
      f <- one_number()[[name]]
      both <- f(~ y1 + y2 , d , na.rm = TRUE)
      expect_equal(coef(both)[["y1"]] , coef(f(~ y1 , d , na.rm = TRUE))[[1]] , info = name)
      expect_equal(coef(both)[["y2"]] , coef(f(~ y2 , d , na.rm = TRUE))[[1]] , info = name)
      expect_equal(as.numeric(SE(both))[2] , as.numeric(SE(f(~ y2 , d , na.rm = TRUE))) , info = name)
    }
    # without na.rm, only the variable with missing values is missing
    d <- update(d , y2 = y1 , y1 = age + 10)
    a <- svygini(~ y1 + y2 , d)
    expect_equal(as.vector(is.na(coef(a))) , c(FALSE , TRUE))
    expect_equal(as.vector(is.na(SE(a))) , c(FALSE , TRUE))
  }
})

test_that("svyby() and the design effects" , {
  for (d in small_ready()) {
    a <- svyby(~ y1 + y2 , ~ rb090 , d , svygini , covmat = TRUE)
    b <- svyby(~ y2 , ~ rb090 , d , svygini)
    expect_equal(a$y2 , b$y2)
    expect_equal(as.numeric(SE(a)[, 2]) , as.numeric(SE(b)))
    expect_equal(dim(vcov(a)) , c(4 , 4))

    a <- deff(svygini(~ y1 + y2 , d , deff = TRUE))
    expect_equal(as.numeric(a)[1] , as.numeric(deff(svygini(~ y1 , d , deff = TRUE))))
    expect_equal(as.numeric(a)[2] , as.numeric(deff(svygini(~ y2 , d , deff = TRUE))))
  }
})

test_that("decompositions and the lorenz curve accept only one variable" , {
  for (name in names(decompositions()))
    expect_error(decompositions()[[name]](~ y1 + y2 , small_ready()$linearized) , "only one variable" , info = name)
})

test_that("formulas without variables, or with interactions, are not accepted" , {
  expect_error(svygini(~ 1 , small_ready()$linearized) , "names of one or more variables")
  expect_error(svygini(~ y1 * y2 , small_ready()$linearized) , "names of one or more variables")
})
