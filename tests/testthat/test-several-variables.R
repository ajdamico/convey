# several variables in formula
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
    for (name in c("gini" , "gini.eurostat" , "zenga" , "zenga.langel" , "arpr" , "fgt.relm" , "fgt.abs" , "gpg" , "rmir" , "qsr")) {
      f <- one_number()[[name]]
      both <- f(~ y1 + y2 , d , na.rm = TRUE)
      expect_equal(coef(both)[["y1"]] , coef(f(~ y1 , d , na.rm = TRUE))[[1]] , info = name)
      expect_equal(coef(both)[["y2"]] , coef(f(~ y2 , d , na.rm = TRUE))[[1]] , info = name)
      expect_equal(as.numeric(SE(both))[2] , as.numeric(SE(f(~ y2 , d , na.rm = TRUE))) , info = name)
    }
    # without na.rm, only the variable with missing values is missing
    d <- update(d , y2 = y1 , y1 = age + 10)
    for (estimator in c("osier" , "eurostat")) {
      a <- svygini(~ y1 + y2 , d , estimator = estimator)
      expect_equal(as.vector(is.na(coef(a))) , c(FALSE , TRUE) , info = estimator)
      expect_equal(as.vector(is.na(SE(a))) , c(FALSE , TRUE) , info = estimator)
    }
  }
})

test_that("svyby() and the design effects" , {
  for (d in small_ready()) for (estimator in c("osier" , "eurostat")) {
    a <- svyby(~ y1 + y2 , ~ rb090 , d , svygini , estimator = estimator , covmat = TRUE)
    b <- svyby(~ y2 , ~ rb090 , d , svygini , estimator = estimator)
    expect_equal(a$y2 , b$y2 , info = estimator)
    expect_equal(as.numeric(SE(a)[, 2]) , as.numeric(SE(b)) , info = estimator)
    expect_equal(dim(vcov(a)) , c(4 , 4) , info = estimator)

    a <- deff(svygini(~ y1 + y2 , d , estimator = estimator , deff = TRUE))
    one <- lapply(list(~ y1 , ~ y2) , function(f) deff(svygini(f , d , estimator = estimator , deff = TRUE)))
    expect_equal(as.numeric(a) , as.numeric(unlist(one)) , info = estimator)
  }
})

test_that("three variables, with svyby() and in databases" , {
  skip_if_not_installed("RSQLite")
  x <- small_sample()
  x$y3 <- x$y1 * 1.1 + x$age * 10
  for (v in c("db040" , "rb090")) x[[v]] <- as.character(x[[v]])
  file <- tempfile(fileext = ".db")
  con <- DBI::dbConnect(RSQLite::SQLite() , file)
  DBI::dbWriteTable(con , "small" , x[c("rb030" , "db040" , "rb050" , "rb090" , "age" , "y1" , "y2" , "y3")])
  DBI::dbDisconnect(con)
  linearized <- svydesign(~ rb030 , strata = ~ db040 , weights = ~ rb050 , data = x)
  database <- svydesign(~ rb030 , strata = ~ db040 , weights = ~ rb050 , data = "small" , dbname = file , dbtype = "SQLite")
  on.exit({
    close(database)
    unlink(file)
  })
  designs <- lapply(
    list(linearized = linearized , replicates = with_seed(4 , as.svrepdesign(linearized , type = "bootstrap" , replicates = 30)) , database = database) ,
    convey_prep
  )
  formulas <- list(~ y1 , ~ y2 , ~ y3)
  for (k in names(designs)) for (name in names(one_number())) {
    d <- designs[[k]]
    f <- one_number()[[name]]
    info <- paste(k , name)
    all <- f(~ y1 + y2 + y3 , d)
    one <- lapply(formulas , f , d)
    expect_named(coef(all) , c("y1" , "y2" , "y3") , info = info)
    expect_equal(as.numeric(coef(all)) , vapply(one , function(a) coef(a)[[1]] , 0) , info = info)
    expect_equal(as.numeric(SE(all)) , vapply(one , function(a) SE(a)[[1]] , 0) , info = info)
    # the covariance of two variables does not depend on the third
    expect_same_scale(unname(vcov(all)[c(1 , 3) , c(1 , 3)]) , unname(vcov(f(~ y1 + y3 , d))) , info = info)
    # the threshold is not of a domain, and the pay gap compares the domains
    if (name %in% c("arpt" , "gpg")) next
    by <- svyby(~ y1 + y2 + y3 , ~ rb090 , d , f , covmat = TRUE)
    for (j in 1:3) {
      i <- 2 * j - 1:0
      single <- svyby(formulas[[j]] , ~ rb090 , d , f , covmat = TRUE)
      expect_equal(as.numeric(coef(by)[i]) , as.numeric(coef(single)) , info = info)
      expect_same_scale(unname(vcov(by)[i , i]) , unname(vcov(single)) , info = info)
    }
    # the covariances between the variables, in one domain
    domain <- f(~ y1 + y2 + y3 , subset(d , rb090 == "female"))
    expect_same_scale(unname(vcov(by)[c(1 , 3 , 5) , c(1 , 3 , 5)]) , unname(vcov(domain)) , info = info)
  }
})

# svylorenz() accepts several, and has its own tests in test-svylorenz.R
test_that("decompositions accept only one variable" , {
  for (name in setdiff(names(decompositions()) , "lorenz"))
    expect_error(decompositions()[[name]](~ y1 + y2 , small_ready()$linearized) , "only one variable" , info = name)
})

test_that("formulas without variables, or with interactions, are not accepted" , {
  expect_error(svygini(~ 1 , small_ready()$linearized) , "names of one or more variables")
  expect_error(svygini(~ y1 * y2 , small_ready()$linearized) , "names of one or more variables")
})

test_that("formulas that name more variables than the function uses" , {
  for (d in small_ready()[c("linearized" , "replicates")]) {
    for (name in names(measures())) {
      expect_error(measures()[[name]](y1 ~ y2 , d) , "without a left side" , info = name)
      expect_error(measures()[[name]](~ y1:y2 , d) , "one or more variables|one variable" , info = name)
      expect_error(measures()[[name]](~ cbind(y1 , y2) , d) , "variables with one column" , info = name)
    }
    expect_error(svyfgt(~ y1 , d , g = 0 , abs_thresh = ~ y1:y2) , "abs_thresh= must have the name of one variable")
    expect_error(svyfgt(~ y1 , d , g = 0 , abs_thresh = y1 ~ y2) , "without a left side")
    for (f in list(~ rb090 + ag , ~ rb090:ag , ag ~ rb090 , ~ 1)) {
      expect_error(svygpg(~ y1 , d , sex = f) , "sex|without a left side")
      expect_error(svyrmir(~ y1 , d , age = f) , "age|without a left side")
    }
    for (f in list(svygeidec , svyjdivdec)) {
      expect_error(f(~ y1 , ~ 1 , d) , "subgroup= must have the name of one variable")
      expect_error(f(~ y1 , ag ~ rb090 , d) , "without a left side")
      expect_error(f(~ y1 , ~ ag + rb090 , d) , "only one variable")
    }
  }
})
