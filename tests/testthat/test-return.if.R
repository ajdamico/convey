# scales of the linearized variables. tied incomes
skip_on_cran()

measures <- c(one_number() , decompositions())
scales <- c("linearized" , "influence" , "hampel" , "rif")

test_that("the scales relate as documented" , {
  x <- small_sample()
  inside <- x$age < 60
  for (k in names(small_ready())) {
    d <- subset(small_ready()[[k]] , age < 60)
    N <- sum(x$rb050[inside])
    for (name in names(measures)) {
      info <- paste(k , name)
      a <- lapply(scales , function(s) measures[[name]](~ y1 , d , return.if = s))
      names(a) <- scales
      est <- as.numeric(unlist(coef(measures[[name]](~ y1 , d))))
      for (s in scales) {
        expect_equal(as.numeric(unlist(coef(a[[s]]))) , est , info = info)
        expect_equal(names(attributes(a[[s]]))[names(attributes(a[[s]])) %in% scales] , s , info = info)
        a[[s]] <- unname(as.matrix(attr(a[[s]] , s)))
      }
      total <- if (name == "isq") est else 0 * est
      expect_equal(nrow(a$linearized) , nrow(x) , info = info)
      expect_equal(a$influence , a$linearized * x$rb050 , info = info)
      expect_equal(a$hampel , N * a$linearized - outer(1 * inside , total) , info = info)
      expect_equal(a$rif , a$hampel + outer(1 * inside , est) , info = info)
      # measures of the domain are zero outside it
      if (!relative(name)) expect_true(all(a$rif[!inside , ] == 0) , info = info)
      # mean of the recentered influence function. the one of the gini depends on 1 / N,
      # and the ones that use a density are approximate
      if (!(name %in% c("rmpg" , "poormed" , "rmir" , "arpt" , "iqalpha" , "qsr" , "isq" , "gini")))
        expect_equal(unname(colSums(a$rif * x$rb050)) / N , est , tolerance = 1e-2 , info = info)
      if (name == "gini") expect_equal(sum(a$rif * x$rb050) / N , est , tolerance = 1e-3)
    }
  }
})

test_that("the default returns nothing, and the previous arguments are the first two scales" , {
  d <- small_ready()$linearized
  for (name in names(measures)) {
    f <- measures[[name]]
    expect_null(attr(f(~ y1 , d) , "linearized"))
    expect_equal(attr(f(~ y1 , d , linearized = TRUE) , "linearized") , attr(f(~ y1 , d , return.if = "linearized") , "linearized"))
    expect_equal(attr(f(~ y1 , d , influence = TRUE) , "influence") , attr(f(~ y1 , d , return.if = "influence") , "influence"))
  }
  expect_error(svygini(~ y1 , d , return.if = "other") , "hampel")
})

test_that("a regression with only an intercept gives the estimate and its standard error" , {
  d <- small_ready()$linearized
  for (name in c("gini" , "gini.eurostat" , "atk" , "gei" , "jdiv" , "zenga" , "zenga.langel" , "gpg" , "fgt.abs" , "watts.abs" , "fgt.relm")) {
    a <- one_number()[[name]](~ y1 , d , return.if = "rif")
    d <- update(d , rif = as.vector(attr(a , "rif")))
    fit <- svyglm(rif ~ 1 , d)
    expect_equal(coef(fit)[[1]] , coef(a)[[1]] , tolerance = 1e-3 , info = name)
    expect_equal(as.numeric(SE(fit)) , as.numeric(SE(a)) , tolerance = 1e-3 , info = name)
  }
})

test_that("rows of the domain with missing incomes" , {
  d <- update(small_ready()$linearized , y1 = ifelse(age %in% 20:25 , NA , y1))
  x <- small_sample()
  dropped <- x$age %in% 20:25
  for (name in c("gini" , "gini.eurostat" , "fgt.abs" , "fgt.relq")) {
    a <- lapply(scales , function(s) attr(one_number()[[name]](~ y1 , subset(d , age < 60) , na.rm = TRUE , return.if = s) , s))
    expect_true(all(a[[1]][dropped] == 0) && all(a[[2]][dropped] == 0))
    expect_true(all(is.na(a[[3]][dropped])) && all(is.na(a[[4]][dropped])))
    expect_false(anyNA(a[[4]][!dropped]))
  }
})

test_that("the population of the influence function leaves out the missing incomes" , {
  x <- small_sample()
  for (k in names(small_ready())) {
    d <- subset(update(small_ready()[[k]] , y1 = ifelse(age %in% 20:25 , NA , y1)) , age < 60)
    used <- x$age < 60 & !(x$age %in% 20:25)
    N <- sum(x$rb050[used])
    for (name in names(measures)) {
      info <- paste(k , name)
      a <- lapply(scales , function(s) measures[[name]](~ y1 , d , na.rm = TRUE , return.if = s))
      names(a) <- scales
      est <- as.numeric(unlist(coef(a$rif)))
      for (s in scales) a[[s]] <- unname(as.matrix(attr(a[[s]] , s)))
      # the influence function of a total takes the size of the population as known
      total <- if (name == "isq") est else 0 * est
      expect_equal(a$hampel[used , ] , (N * a$linearized - outer(1 * used , total))[used , ] , info = info)
      expect_equal(a$rif[used , ] , (a$hampel + outer(1 * used , est))[used , ] , info = info)
    }
  }
})

test_that("people with the same income and the same weight have the same linearized variable" , {
  x <- small_sample()
  expect_gt(sum(duplicated(x$y1)) , 500)
  for (k in names(small_ready()))
    for (name in setdiff(names(one_number()) , c("zenga" , "gpg" , "rmir"))) {
      z <- as.vector(attr(one_number()[[name]](~ y1 , small_ready()[[k]] , return.if = "linearized") , "linearized"))
      # the one of the gini coefficient also has a term with the own weight
      if (name == "gini") z <- z - 2 * x$rb050 * x$y1 / (sum(x$rb050) * sum(x$rb050 * x$y1))
      expect_lt(max(tapply(z , x$y1 , function(v) diff(range(v)))) / sd(z) , 1e-10 , label = paste(k , name))
    }
})

test_that("tied incomes in the gini coefficient" , {
  x <- small_sample()
  w <- x$rb050
  set.seed(5)
  o <- sample(nrow(x))
  tied <- which(x$y1 %in% x$y1[duplicated(x$y1)])
  for (estimator in c("osier" , "eurostat")) {
    z <- CalcGini_IF(x$y1 , w , estimator)

    # the order of the rows does not matter
    expect_equal(CalcGini_IF(x$y1[o] , w[o] , estimator) , z[o] , tolerance = 1e-10 , info = estimator)

    # derivatives of the estimate with respect to the weights of people with tied incomes
    for (i in tied[c(1 , 100 , 500)]) {
      up <- down <- w
      up[i] <- w[i] + 1e-2
      down[i] <- w[i] - 1e-2
      expect_equal((CalcGini(x$y1 , up , estimator) - CalcGini(x$y1 , down , estimator)) / 2e-2 , z[i] , tolerance = 1e-5 , info = estimator)
    }
  }
})
