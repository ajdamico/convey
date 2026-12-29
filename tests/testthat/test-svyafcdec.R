# decompositions of the Alkire-Foster measures

# Alkire and others (2015), tables 5.3 and 5.4
test_that("Alkire and others (2015), tables 5.3 and 5.4" , {
  x <- data.frame(income = c(0 , 1 , 1 , 0) , schooling = c(0 , 0 , 1 , 1) , malnourished = c(0 , 0 , 1 , 0) , sanitation = c(0 , 1 , 1 , 0))
  d <- convey_prep(suppressWarnings(svydesign(~ 1 , data = x)))
  md <- multidimensional(stats::setNames(rep(list(TRUE) , 4) , names(x)) , weights = c(0.4 , 0.25 , 0.25 , 0.1) , k = 0.4)
  expect_equal(unname(coef(svyafcdec(md , d , type = "raw"))) , c(0.5 , 0.5 , 0.25 , 0.5))
  expect_equal(unname(coef(svyafcdec(md , d , type = "censored"))) , c(0.5 , 0.25 , 0.25 , 0.5))
  expect_equal(round(unname(coef(svyafcdec(md , d))) , 3) , c(0.533 , 0.167 , 0.167 , 0.133))
})

test_that("Alkire and others (2015), table 5.6" , {
  X <- rbind(c(0 , 0 , 0 , 1 , 0 , 0 , 0 , 0 , 1 , 0) , c(1 , 1 , 0 , 1 , 1 , 0 , 1 , 0 , 1 , 1) , c(0 , 0 , 1 , 0 , 1 , 1 , 1 , 0 , 1 , 0) , c(1 , 0 , 0 , 1 , 1 , 0 , 0 , 0 , 1 , 1))
  colnames(X) <- c("sc" , "at" , "n" , "m" , "e" , "s" , "w" , "f" , "c" , "a")
  d <- convey_prep(svydesign(~ 1 , weights = ~ size , data = data.frame(X , size = c(4 , 7 , 5 , 4) , region = c("urban" , "urban" , "rural" , "rural"))))
  md <-
    multidimensional(
      stats::setNames(rep(list(TRUE) , 10) , colnames(X)) ,
      blocks = rep(c("education" , "health" , "living") , c(2 , 2 , 6)) , k = 1
    )
  # nobody is deprived in f, and everybody is in c
  dec <- function(...) coef(suppressWarnings(svyafcdec(md , d , ...)))
  expect_equal(unname(round(dec(type = "censored") , 2)) , c(0.55 , 0.35 , 0.25 , 0.55 , 0.8 , 0.25 , 0.6 , 0 , 0.8 , 0.55))
  expect_equal(unname(round(100 * dec())) , c(20 , 13 , 9 , 20 , 10 , 3 , 7 , 0 , 10 , 7))
  expect_equal(round(dec(type = "subgroup" , subgroup = ~ region)[["urban"]] , 2) , 0.56)
  expect_equal(dec(level = "block") , c(education = 0.55 + 0.35 , health = 0.25 + 0.55 , living = (0.8 + 0.25 + 0.6 + 0.8 + 0.55) / 3) / 6 / 0.45)
})

skip_on_cran()

test_that("the parts are the means and the ratios of survey" , {
  for (d in afc_designs())
    for (s in list(d , subset(d , ag == "old"))) {
      s <- update(
        s , a = 1 * (y < 10000) , b = 1 * (school == "none") , c = 1 * nowater , e = 1 * (water != "pipe") ,
        poor = 1 * (2 * a + b + c + e >= 2) , ca = a * poor , cb = b * poor , cc = c * poor , ce = e * poor ,
        index = (2 * ca + cb + cc + ce) / 5 , wa = 2 * ca / 5 , wb = cb / 5 , wc = cc / 5 , we = ce / 5 , w2 = wc + we ,
        male = index * (rb090 == "male") , female = index * (rb090 == "female")
      )
      md <- afc_dimensions(weights = c(2 , 1 , 1 , 1) , blocks = c("money" , "school" , "home" , "home") , k = 2)
      same <- function(x , m) {
        expect_equal(unname(coef(x)) , as.numeric(coef(m)))
        expect_equal(unname(vcov(x)) , unname(matrix(as.numeric(vcov(m)) , length(coef(x)))))
      }
      same(svyafcdec(md , s , type = "raw") , svymean(~ a + b + c + e , s))
      same(svyafcdec(md , s , type = "censored") , svymean(~ ca + cb + cc + ce , s))
      same(svyafcdec(md , s , type = "poor") , svyratio(~ ca + cb + cc + ce , ~ poor , s , covmat = TRUE))
      ratio <- function(f) svyratio(f , ~ index , s , covmat = TRUE)
      same(svyafcdec(md , s) , ratio(~ wa + wb + wc + we))
      same(svyafcdec(md , s , level = "block") , ratio(~ wa + wb + w2))
      a <- svyafcdec(md , s , type = "subgroup" , subgroup = ~ rb090)
      same(a , if (names(coef(a))[1] == "male") ratio(~ male + female) else ratio(~ female + male))
      # the shares add up to 1, without error
      expect_equal(sum(coef(svyafcdec(md , s))) , 1)
      expect_equal(sum(vcov(svyafcdec(md , s))) , 0)
    }
})

test_that("clusters, stages and finite populations" , {
  x <- afc_data()
  households <- svydesign(~ db030 , strata = ~ db040 , weights = ~ rb050 , data = x)
  schools <- new.env()
  data(api , package = "survey" , envir = schools)
  two.stage <- svydesign(~ dnum + snum , fpc = ~ fpc1 + fpc2 , data = schools$apiclus2)
  two.stage <- update(two.stage , y = 20 * api00 , nowater = stype == "H" , binary = 1 * (awards == "No") , ag = both)
  designs <- list(
    clusters = households , two.stage = two.stage ,
    replicates = with_seed(8 , as.svrepdesign(households , type = "bootstrap" , replicates = 20)) ,
    jackknife = as.svrepdesign(households , type = "JKn")
  )
  # the clusters matter: the standard errors are not the ones of a sample of people
  expect_lt(length(unique(x$db030)) , nrow(x))
  md <- multidimensional(list(y = 12000 , nowater = TRUE , binary = TRUE) , weights = c(2 , 1 , 1) , k = 2)
  for (name in names(designs)) {
    whole <- convey_prep(designs[[name]])
    group <- as.character(whole$variables$ag)
    for (s in list(whole , subset(whole , ag == group[1]))) {
      s <- update(s , a = 1 * (y < 12000) , b = 1 * nowater , c = 1 * (binary == 1) , poor = 1 * (2 * a + b + c >= 2))
      s <- update(s , ca = a * poor , cb = b * poor , cc = c * poor , wa = ca / 2 , wb = cb / 4 , wc = cc / 4 , index = wa + wb + wc)
      same <- function(type , m) {
        r <- svyafcdec(md , s , type = type)
        expect_equal(unname(coef(r)) , as.numeric(coef(m)) , info = paste(name , type))
        expect_equal(as.numeric(vcov(r)) , as.numeric(vcov(m)) , info = paste(name , type))
      }
      same("raw" , svymean(~ a + b + c , s))
      same("censored" , svymean(~ ca + cb + cc , s))
      same("poor" , svyratio(~ ca + cb + cc , ~ poor , s , covmat = TRUE))
      same("contribution" , svyratio(~ wa + wb + wc , ~ index , s , covmat = TRUE))
      m <- svymean(~ poor + index , s)
      r <- svyafc(md , s)
      expect_equal(unname(coef(r)[c(1 , 3)]) , as.numeric(coef(m)) , info = name)
      expect_equal(as.numeric(vcov(r)[c(1 , 3) , c(1 , 3)]) , as.numeric(vcov(m)) , info = name)
    }
  }
})

test_that("the scales of the linearized variables" , {
  scales <- c("linearized" , "influence" , "hampel" , "rif")
  md <- multidimensional(list(y = 10000 , nowater = TRUE , school = "primary") , blocks = list(money = "y" , other = c("nowater" , "school")) , k = 1)
  calls <- list(
    list(type = "contribution") , list(type = "contribution" , level = "block") , list(type = "raw") ,
    list(type = "censored") , list(type = "poor") , list(type = "subgroup" , subgroup = ~ rb090)
  )
  for (d in afc_designs()) {
    s <- subset(d , ag == "old")
    inside <- unname(1 * (weights(s , "sampling") != 0))
    w <- weights(d , "sampling")
    N <- sum(w * inside)
    for (call in calls) {
      f <- function(...) do.call(svyafcdec , c(list(md , s) , call , list(...)))
      z <- lapply(stats::setNames(scales , scales) , function(scale) {
        a <- f(return.if = scale)
        expect_equal(intersect(names(attributes(a)) , scales) , scale)
        expect_equal(numbers(a) , numbers(f()))
        unname(as.matrix(attr(a , scale)))
      })
      info <- paste(unlist(call[c("type" , "level")]) , collapse = " ")
      expect_equal(z$linearized , unname(attr(f(linearized = TRUE) , "linearized")) , info = info)
      expect_equal(z$influence , z$linearized * w , info = info)
      expect_equal(z$hampel , N * z$linearized , info = info)
      expect_equal(z$rif , z$hampel + outer(inside , unname(coef(f()))) , info = info)
      # the weighted mean of the last one is the estimate
      expect_equal(colSums(z$rif * w) / N , unname(coef(f())) , info = info)
      if (!has_replicates(d)) expect_equal(as.numeric(SE(svytotal(z$linearized , d))) , unname(SE(f())) , info = info)
    }
  }
})

test_that("contributions with gaps, and with a function of the count" , {
  d <- afc_designs()$linearized
  md <- multidimensional(list(y = 10000 , wealth = 9000) , weights = c(2 , 1) , k = 2)
  for (g in 1:2) {
    s <- update(
      d , poor = y < 10000 , gy = 2 / 3 * poor * pmax(1 - y / 10000 , 0) ^ g , gw = 1 / 3 * poor * pmax(1 - wealth / 9000 , 0) ^ g , index = gy + gw
    )
    a <- svyafcdec(md , s , g = g)
    r <- svyratio(~ gy + gw , ~ index , s , covmat = TRUE)
    expect_equal(unname(coef(a)) , as.numeric(coef(r)))
    expect_equal(as.numeric(vcov(a)) , as.numeric(vcov(r)))
    # the rates do not use the gaps
    expect_equal(numbers(svyafcdec(md , s , type = "censored" , g = g)) , numbers(svyafcdec(md , s , type = "censored")))
  }
  f <- function(c) c ^ 2
  a <- svyafcdec(md , d , k = 0 , type = "subgroup" , subgroup = ~ ag , count_fun = f)
  total <- coef(svyafc(md , d , k = 0 , count_fun = f))[["index"]]
  each <- svyby(formula(md) , ~ ag , d , svyafc , md = md , k = 0 , count_fun = f)$index
  shares <- coef(svymean(~ ag , d))
  expect_equal(unname(coef(a)) , unname(shares * each / total))
  expect_error(svyafcdec(md , d , count_fun = f) , "subgroup")
})

test_that("relative thresholds: linearized and replicate designs, and one dimension" , {
  d <- afc_designs()$linearized
  r <- convey_prep(with_seed(5 , as.svrepdesign(small_design(afc_data()) , type = "bootstrap" , replicates = 300)))
  md <- multidimensional(list(y = relq() , wealth = list(type_thresh = "relm" , percent = 0.5) , nowater = TRUE) , weights = c(2 , 1 , 1) , k = 2)
  calls <- list(
    raw = function(d) svyafcdec(md , d , type = "raw") ,
    censored = function(d) svyafcdec(md , d , type = "censored") ,
    poor = function(d) svyafcdec(md , d , type = "poor") ,
    contribution = function(d) svyafcdec(md , d) ,
    subgroup = function(d) svyafcdec(md , d , type = "subgroup" , subgroup = ~ ag) ,
    gaps = function(d) svyafcdec(md[1:2] , d , g = 1) ,
    gaps.subgroup = function(d) svyafcdec(md[1:2] , d , g = 1 , type = "subgroup" , subgroup = ~ ag)
  )
  for (name in names(calls)) {
    a <- quietly(calls[[name]](d))
    b <- quietly(calls[[name]](r))
    expect_equal(coef(a) , coef(b) , info = name)
    expect_equal(SE(a) , SE(b) , tolerance = 0.15 , info = name)
  }
  # the raw rate is the one of svyarpr()
  for (s in list(d , r , subset(d , ag == "old"))) {
    a <- quietly(svyafcdec(md , s , type = "raw"))
    b <- quietly(svyarpr(~ y , s , strict = TRUE))
    expect_equal(c(coef(a)[["y"]] , SE(a)[["y"]]) , c(coef(b)[[1]] , SE(b)[[1]]))
  }
  # the index of svyafc() is the sum of the weighted censored rates, with the same error
  for (s in list(d , r)) {
    a <- svycontrast(quietly(svyafcdec(md , s , type = "censored")) , c(2 , 1 , 1) / 4)
    b <- quietly(svyafc(md , s))
    expect_equal(c(coef(a)[[1]] , SE(a)[[1]]) , c(coef(b)[["M0"]] , SE(b)[["M0"]]))
    # and the intensity is the one of the shares of the poor
    a <- svycontrast(quietly(svyafcdec(md , s , type = "poor")) , c(2 , 1 , 1) / 4)
    expect_equal(c(coef(a)[[1]] , SE(a)[[1]]) , c(coef(b)[["A"]] , SE(b)[["A"]]))
  }
})

test_that("relative thresholds with gaps, against numerical derivatives" , {
  # with a share of the mean as the threshold, gaps, and anyone deprived counted as poor, the
  # estimates have no jumps: the linearized variables are the derivatives in the weights
  x <- afc_data()
  md <- multidimensional(list(y = list(type_thresh = "relm" , percent = 0.6) , wealth = 9000) , weights = c(2 , 1) , k = 1)
  prepare <- function(w , domain) {
    d <- convey_prep(svydesign(~ 1 , weights = w , data = x))
    if (domain) subset(d , ag == "old") else d
  }
  people <- c(which(x$y < 8000)[1:4] , which(x$y > 20000)[1:4])
  for (g in 1:2) for (domain in c(FALSE , TRUE)) {
    calls <- list(
      index = function(d) quietly(svyafc(md , d , g = g , linearized = TRUE)) ,
      contribution = function(d) quietly(svyafcdec(md , d , g = g , linearized = TRUE)) ,
      subgroup = function(d) quietly(svyafcdec(md , d , g = g , type = "subgroup" , subgroup = ~ rb090 , linearized = TRUE))
    )
    for (name in names(calls)) {
      f <- calls[[name]]
      # H and A do have jumps
      these <- if (name == "index") 3 else 1:2
      lin <- attr(f(prepare(x$rb050 , domain)) , "linearized")[people , these]
      numerical <- t(vapply(people , function(i) {
        h <- 1e-3 * x$rb050[i]
        up <- down <- x$rb050
        up[i] <- up[i] + h
        down[i] <- down[i] - h
        unname((coef(f(prepare(up , domain))) - coef(f(prepare(down , domain))))[these] / (2 * h))
      } , numeric(length(these))))
      scale <- max(abs(numerical))
      expect_equal(as.numeric(lin) / scale , as.numeric(numerical) / scale , tolerance = 1e-5 , info = paste(name , g , domain))
    }
  }
})

test_that("svyby() gives the results of the domains" , {
  md <- multidimensional(list(y = relq() , school.na = "secondary" , nowater = TRUE) , blocks = c("a" , "b" , "b") , k = 1 , na.rm = TRUE)
  for (d in afc_designs())
    for (call in list(list(type = "contribution") , list(type = "contribution" , level = "block") , list(type = "censored") , list(type = "poor"))) {
      a <- quietly(do.call(svyby , c(list(formula(md) , ~ ag , d , svyafcdec , md = md , covmat = TRUE) , call)))
      n <- length(coef(a)) / 2
      for (g in 1:2) {
        b <- quietly(do.call(svyafcdec , c(list(md , subset(d , ag == levels(d$variables$ag)[g])) , call)))
        i <- g + 2 * (seq_len(n) - 1)
        expect_equal(unname(coef(a)[i]) , unname(coef(b)))
        expect_equal(unname(vcov(a)[i , i]) , unname(vcov(b)))
      }
    }
})

test_that("domains and replicates with an index of 0" , {
  md <- multidimensional(list(y = 9000 , wealth = 9000 , nowater = TRUE) , weights = c(2 , 1 , 1) , k = 3)
  for (d in afc_designs()) {
    d <- update(d , group = ifelse(y < 9000 , "some" , "none"))
    s <- subset(d , group == "none")
    expect_warning(a <- svyafcdec(md , s) , "the index is 0")
    expect_true(all(is.na(numbers(a))))
    expect_equal(unname(coef(svyafcdec(md , s , type = "censored"))) , c(0 , 0 , 0))
    expect_warning(a <- svyafcdec(md , s , type = "poor") , "nobody is poor")
    expect_true(all(is.na(numbers(a))))
    expect_warning(b <- svyby(formula(md) , ~ group , d , svyafcdec , md = md , covmat = TRUE) , "the index is 0")
    expect_equal(unname(is.na(diag(vcov(b)))) , rep(c(TRUE , FALSE) , 3))
    expect_equal(unname(vcov(b)[c(2 , 4 , 6) , c(2 , 4 , 6)]) , unname(vcov(svyafcdec(md , subset(d , group == "some")))))
  }
  d <- afc_designs()$replicates
  few <- which(d$variables$nowater)[1:3]
  s <- subset(update(d , rare = seq_along(y) %in% few , half = y < 11000 , a = seq_along(y) %in% c(few , 1:400)) , a)
  md <- multidimensional(list(rare = TRUE , half = TRUE) , weights = c(2 , 1) , k = 2)
  expect_message(a <- svyafcdec(md , s , return.replicates = TRUE) , "the index is 0 in")
  expect_false(anyNA(a$replicates))
  expect_equal(unname(rowSums(a$replicates)) , rep(1 , nrow(a$replicates)))
  expect_message(a <- svyafcdec(md , s , type = "poor" , return.replicates = TRUE) , "nobody is poor in .* use the shares")
  expect_false(anyNA(a$replicates))
})

test_that("missing values, also in the subgroup" , {
  dims <- list(y = 10000 , school.na = "secondary")
  for (d in afc_designs()) {
    d <- update(d , sub = factor(ifelse(seq_along(y) <= 70 , NA , as.character(ag))))
    expect_true(all(is.na(coef(svyafcdec(multidimensional(dims , k = 1) , d)))))
    md <- multidimensional(dims , k = 1 , na.rm = TRUE)
    whole <- subset(d , !is.na(school.na))
    expect_equal(numbers(svyafcdec(md , d)) , numbers(svyafcdec(md , whole)))
    expect_message(a <- svyafcdec(md , d , type = "subgroup" , subgroup = ~ sub) , "70 people with a missing subgroup")
    expect_equal(numbers(a) , numbers(svyafcdec(md , subset(whole , !is.na(sub)) , type = "subgroup" , subgroup = ~ sub)))
    keep <- svyafcdec(multidimensional(dims["y"] , k = 1) , d , type = "subgroup" , subgroup = ~ sub)
    expect_true(all(is.na(coef(keep))))
  }
})

test_that("arguments, warnings, printed output and linearized variables" , {
  d <- afc_designs()$linearized
  md <- afc_dimensions(k = 2)
  expect_error(svyafcdec(md , d , level = "block") , "no blocks")
  expect_error(svyafcdec(update(md , blocks = c("a" , "a" , "b" , "b")) , d , type = "raw" , level = "block") , "only for")
  expect_error(svyafcdec(md , d , type = "subgroup") , "subgroup= is needed")
  expect_error(svyafcdec(md , d , subgroup = ~ ag) , "only for it")
  expect_error(svyafcdec(md , d , k = 1:2) , "only one value")
  expect_error(svyafcdec(md , d , g = 1) , "only numeric")
  expect_error(svyafcdec(~ y , d , cutoffs = list(1)) , "multidimensional")
  expect_error(svyafcdec(md , d , type = "subgroup" , subgroup = "ag") , "must be a formula")
  f <- function(c) c ^ 2
  expect_output(print(svyafcdec(md , d , k = 0 , type = "subgroup" , subgroup = ~ ag , count_fun = f)) , "Contribution of each subgroup to the index")
  expect_output(print(svyafcdec(md , afc_designs()$replicates , return.replicates = TRUE)) , "Contribution of each dimension")
  # raw rates do not use k, so there is no warning without it
  expect_silent(svyafcdec(afc_dimensions() , d , type = "raw"))
  expect_warning(svyafcdec(afc_dimensions() , d) , "`k` was not set" , fixed = TRUE)
  expect_warning(svyafcdec(update(md , y = relq()) , d) , class = "convey_experimental")

  expect_output(print(svyafcdec(md , d)) , "Contribution of each dimension to M0, poor: at least 2 of 4")
  expect_output(print(svyafcdec(md , d , type = "raw")) , "People deprived in each dimension\n")
  expect_output(print(svyafcdec(md , d , type = "poor")) , "Share of the poor deprived in each dimension, poor: at least 2 of 4")
  expect_equal(svyafcdec(md , d , type = "poor" , g = 1) , svyafcdec(md , d , type = "poor"))
  # the raw rates are printed with the censored ones, and not with the others
  a <- svyafcdec(md , d , type = "censored")
  expect_equal(attr(a , "extra")$raw , coef(svyafcdec(md , d , type = "raw")))
  expect_output(print(a) , "coef +SE +raw.*raw: everyone deprived")
  expect_no_match(capture.output(print(svyafcdec(md , d , type = "poor"))) , "raw")
  for (s in afc_designs()) {
    a <- svyafcdec(md , subset(s , ag == "old") , linearized = TRUE , deff = TRUE)
    expect_equal(dim(attr(a , "linearized")) , c(nrow(s) , 4))
    if (!has_replicates(s)) expect_equal(as.numeric(SE(svytotal(attr(a , "linearized") , s))) , unname(SE(a)))
    expect_output(print(a) , "DEff")
  }
})

test_that("the results of the branch svyafc" , {
  cases <- branch_cases()
  cases <- cases[cases$design == "linearized" ,]
  stored <- readRDS("reference-svyafcdec.rds")
  for (i in seq_len(nrow(cases))) {
    case <- cases[i ,]
    md <- multidimensional(branch_thresholds[[case$variables]] , weights = branch_weights[[case$variables]] , na.rm = "omit" , k = case$k)
    now <- list(
      raw = svyafcdec(md , branch_design(case) , type = "raw") ,
      contribution = suppressMessages(svyafcdec(md , branch_design(case) , g = case$g)) ,
      subgroup = suppressMessages(svyafcdec(md , branch_design(case) , g = case$g , type = "subgroup" , subgroup = ~ rb090))
    )
    for (v in names(now)) expect_equal(numbers(now[[v]]) , stored[[i]][[v]] , tolerance = 1e-10 , info = paste(v , paste(unlist(case) , collapse = " ")))
  }
})

test_that("database-backed designs" , {
  skip_if_not_installed("RSQLite")
  with_database("eusilc" , function(linearized , replicates) {
    md <- multidimensional(list(eqincome = relq() , hy050n = 500 , pb220a = list(deprived = c("EU" , "Other"))) , k = 2 , na.rm = TRUE)
    for (pair in list(list(linearized , linearized_design()) , list(replicates , replicate_design()))) {
      a <- lapply(pair , function(d) quietly(svyafcdec(md , d)))
      expect_equal(numbers(a[[1]]) , numbers(a[[2]]))
      a <- lapply(pair , function(d) quietly(svyafcdec(md , d , type = "subgroup" , subgroup = ~ rb090)))
      expect_equal(coef(a[[1]])[names(coef(a[[2]]))] , coef(a[[2]]))
      expect_equal(SE(a[[1]])[["male"]] , SE(a[[2]])[["male"]])
    }
  })
})

test_that("the graphs run, and leave the margins as they were" , {
  d <- afc_designs()$linearized
  md <- afc_dimensions(blocks = c("money" , "education" , "housing" , "housing") , k = 1)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  old <- graphics::par("mar")
  expect_silent(plot(svyafc(md , d)))
  expect_silent(plot(suppressWarnings(svyafc(md , d , k = seq(0.5 , 3 , 0.5)))))
  for (type in c("contribution" , "raw" , "censored" , "poor")) expect_silent(plot(svyafcdec(md , d , type = type)))
  expect_silent(plot(svyafcdec(md , d , level = "block")))
  expect_silent(plot(svyafcdec(md , d , type = "subgroup" , subgroup = ~ ag)))
  expect_silent(plot(svyafcdec(md , afc_designs()$replicates , return.replicates = TRUE)))
  expect_error(plot(svyafc(multidimensional(list(ym = 1e4) , k = 1) , d)) , "nothing to draw")
  expect_error(plot(svyafcdec(multidimensional(list(ym = 1e4) , k = 1) , d)) , "nothing to draw")
  expect_equal(graphics::par("mar") , old)
})

test_that("svyafcdec with groups that are crossed" , {
  md <- multidimensional(list(y = 11000 , age = 30) , k = 1)
  for (d in small_prepared()[c("linearized" , "replicates")]) {
    a <- svyafcdec(md , d , type = "subgroup" , subgroup = ~ ag:rb090)
    b <- svyafcdec(md , d , type = "subgroup" , subgroup = ~ interaction(ag , rb090))
    expect_length(coef(a) , 4)
    expect_same_estimates(a , b)
  }
})
