skip_on_cran()

m <- measures()

test_that("the kinds of replicate weights give the same results" , {
  p <- small_prepared()[c("replicates" , "uncompressed" , "combined")]
  for (d in list(p , lapply(p , function(z) subset(z , age < 60))))
    for (name in names(m)) {
      a <- m[[name]](~ y , d$replicates)
      for (k in c("uncompressed" , "combined"))
        expect_same_estimates(m[[name]](~ y , d[[k]]) , a , info = paste(name , k))
    }
})

test_that("degrees of freedom are the ones of the survey package" , {
  x <- small_designs()
  p <- small_prepared()
  for (k in names(p)) {
    expect_equal(degf(p[[k]]) , degf(x[[k]]))
    expect_equal(degf(subset(p[[k]] , age < 60)) , degf(subset(x[[k]] , age < 60)))
    # a domain with fewer people than replicates
    few <- small_data()$rb030[1:10]
    if (has_replicates(p[[k]])) {
      expect_lt(degf(subset(p[[k]] , rb030 %in% few)) , degf(p[[k]]))
      expect_equal(degf(subset(p[[k]] , rb030 %in% few)) , degf(subset(x[[k]] , rb030 %in% few)))
    }
  }
})

test_that("a domain of a domain" , {
  for (d in small_prepared()) {
    a <- subset(subset(d , age < 60) , hsize > 2)
    b <- subset(d , age < 60 & hsize > 2)
    for (name in c("gini" , "gini.eurostat" , "arpr" , "fgt.relq" , "poormed"))
      expect_same_estimates(m[[name]](~ y , a) , m[[name]](~ y , b) , info = name)
  }
})

test_that("[ is the same as subset()" , {
  x <- small_data()
  young <- x$age < 60
  large <- which(x$hsize > 2)
  both <- which(young & x$hsize > 2)
  selected <- function(d) which(as.vector(weights(d , "sampling")) != 0)
  for (k in names(small_prepared())) {
    d <- small_prepared()[[k]]
    # rows chosen with logical, positive and negative indices. all the rows are kept
    b <- d[young ,]
    expect_identical(selected(b) , which(young))
    b2 <- b[large ,]
    expect_identical(selected(b2) , both)
    b3 <- b2[-both[1:5] ,]
    expect_identical(selected(b3) , both[-(1:5)])
    for (z in list(b , b2 , b3)) expect_equal(nrow(z) , nrow(x))
    expect_equal(degf(b) , degf(small_designs()[[k]][young ,]))
    expect_error(d[c(1 , 1 , 2) ,])

    # every measure, also with a threshold relative to the full sample
    a <- subset(d , age < 60 & hsize > 2)
    for (name in names(m)) {
      info <- paste(k , name)
      expect_same_estimates(m[[name]](~ y , b2) , m[[name]](~ y , a) , info = info)
      expect_same_estimates(m[[name]](~ y , subset(b , hsize > 2)) , m[[name]](~ y , a) , info = info)
    }

    for (name in c("gini" , "gini.eurostat")) {
      g <- m[[name]](~ y , b2 , linearized = TRUE , deff = TRUE)
      g0 <- m[[name]](~ y , a , linearized = TRUE , deff = TRUE)
      expect_equal(attr(g , "index") , attr(g0 , "index") , info = name)
      expect_equal(attr(g , "linearized") , attr(g0 , "linearized") , info = name)
      expect_equal(deff(g) , deff(g0) , info = name)
    }
  }
})

test_that("designs with unequal probabilities (pps)" , {
  data(election , package = "survey" , envir = environment())
  pps <- convey_prep(svydesign(id = ~ 1 , fpc = ~ p , data = election_pps , pps = "brewer"))
  probs <- convey_prep(svydesign(id = ~ 1 , probs = ~ p , data = election_pps))
  for (name in c("gini" , "gini.eurostat")) {
    a <- m[[name]](~ Bush , pps)
    b <- m[[name]](~ Bush , probs , linearized = TRUE)
    expect_equal(coef(a) , coef(b) , info = name)
    z <- svytotal(~ z , update(pps , z = as.vector(attr(b , "linearized"))))
    expect_equal(as.numeric(SE(a)) , as.numeric(SE(z)) , info = name)
    expect_true(is.finite(SE(m[[name]](~ Bush , subset(pps , Kerry > 20000)))) , info = name)
  }
})

test_that("update() on a domain keeps the full sample" , {
  size <- function(x) length(serialize(x , NULL))
  for (d in small_prepared()[c("linearized" , "replicates")]) {
    s <- subset(d , age < 60)
    u <- s
    for (i in 1:5) u <- update(u , z = y * 2)
    expect_same_estimates(m$fgt.relq(~ y , u) , m$fgt.relq(~ y , s))
    expect_lt(size(u) , 1.15 * size(s))
    u1 <- update(s , y = y * 1)
    expect_same_estimates(m$arpr(~ y , u1) , m$arpr(~ y , s))
    # saved and read again
    file <- tempfile()
    on.exit(unlink(file))
    saveRDS(u , file)
    expect_same_estimates(m$fgt.relq(~ y , readRDS(file)) , m$fgt.relq(~ y , s))
  }
})

test_that("the attribute full_design is kept" , {
  expect_true(all(c("repweights" , "scale" , "rscales") %in% names(attr(small_prepared()$replicates , "full_design"))))
})

test_that("nobody in the domain" , {
  for (d in lapply(small_designs()[c("linearized" , "replicates")] , convey_prep)) {
    d <- update(d , none = NA_real_)
    f <- c(measures() , cdf = function(formula , design , ...) icdf(formula , design , 15000 , ...))
    for (name in setdiff(names(f) , "rmir")) {
      a <- suppressWarnings(f[[name]](~ y , subset(d , age > 200)))
      expect_true(all(is.na(c(coef(a) , SE(a)))) , info = name)
    }
    for (g in list(function(...) svyisq(... , alpha = 0.3) , svyqsr , function(...) icdf(... , 15000))) {
      a <- g(~ none , d , na.rm = TRUE)
      expect_true(is.na(coef(a)) && is.na(SE(a)))
    }
  }
})

test_that("the total of svyisq in replicates with nobody from the domain" , {
  # it is zero in these replicates, as in svytotal()
  x <- data.frame(y = c(10 , 20 , 30 , 40) , w = 2 , g = c(1 , 1 , 2 , 2))
  rw <- cbind(c(0 , 0 , 4 , 4) , c(4 , 4 , 0 , 0) , c(2 , 2 , 2 , 2))
  d <- convey_prep(svrepdesign(weights = ~ w , repweights = rw , data = x , type = "bootstrap" , combined.weights = TRUE))
  d <- subset(d , g == 1)
  expect_same_estimates(svyisq(~ y , d , alpha = 1) , svytotal(~ y , d))
})
