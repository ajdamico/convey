# The only file, with the first part of test-published.R, that also runs on cran. Every
# function is run once, on 126 schools of a two-stage sample of the survey package, in about
# one second. The results do not depend on random numbers or on other packages.

quick_design <- function()
  once("quick" , {
    e <- new.env()
    utils::data("api" , package = "survey" , envir = e)
    x <- e$apiclus2
    # variables with the names used by measures()
    x$y <- exp(x$api00 / 150)
    x$rb090 <- factor(ifelse(x$awards == "Yes" , "male" , "female"))
    x$ag <- factor(x$stype == "E" , labels = c("young" , "old"))
    x$age <- x$meals
    convey_prep(svydesign(id = ~ dnum + snum , fpc = ~ fpc1 + fpc2 , data = x))
  })
quick_measures <- function()
  lapply(measures(abs = 60 , rich.abs = 150) , function(f) function(...) suppressWarnings(f(...) , classes = "convey_experimental"))

# estimates followed by standard errors. version 1.0.1 gives the same values, except for the
# standard error of rich.relq, which has another default bandwidth since version 1.3.0, and
# for two estimators that it did not have, computed by hand: gini.eurostat with the formulas
# of Langel and Tille (2013), and zenga.langel by numerical integration of the zenga curve
stored <- list(
  arpt = c(46.6422932 , 11.1609402) ,
  arpr = c(0.302583026 , 0.0478426769) ,
  poormed = c(28.4078827 , 8.54139545) ,
  rmpg = c(0.390941552 , 0.0915450948) ,
  rmir = c(0.254955396 , 0.0679120092) ,
  gpg = c(0.697679104 , 0.0453641099) ,
  iqalpha = c(44.4041678 , 11.2879457) ,
  isq = c(48608.1294 , 12121.5997) ,
  qsr = c(10.0090294 , 1.45880858) ,
  gini = c(0.488794312 , 0.033319243) ,
  gini.eurostat = c(0.4719804659 , 0.0328423769) ,
  zenga = c(0.829244925 , 0.0216662655) ,
  zenga.langel = c(0.7959872461 , 0.0181542072) ,
  lorenz = c(0.0564235489 , 0.161596378 , 0.00740763033 , 0.0136578491) ,
  atk = c(0.17718401 , 0.021764463) ,
  gei = c(0.403176383 , 0.0459749505) ,
  geidec = c(0.36391046 , 0.341895909 , 0.0220145506 , 0.057440907 , 0.0517911003 , 0.0126300864) ,
  jdiv = c(0.767086843 , 0.0996697527) ,
  jdivdec = c(0.767086843 , 0.72136765 , 0.0457191925 , 0.0996697527 , 0.0880621058 , 0.0265871204) ,
  fgt.abs = c(0.159013448 , 0.0454634473) ,
  fgtdec.abs = c(0.0750046156 , 0.412546125 , 0.159013448 , 0.385444046 , 0.111875125 , 0.023873793 , 0.0901442099 , 0.0454634473 , 0.0405403784 , 0.0398330148) ,
  watts.abs = c(0.218665641 , 0.0648550967) ,
  wattsdec.abs = c(0.218665641 , 0.412546125 , 0.486855298 , 0.0431839568 , 0.0648550967 , 0.0901442099 , 0.0659669444 , 0.00669303089) ,
  rich.abs = c(0.203699536 , 0.0615532187) ,
  fgt.relq = c(0.0993829649 , 0.031245598) ,
  fgtdec.relq = c(0.0381141177 , 0.302583026 , 0.0993829649 , 0.328448579 , 0.0838167337 , 0.0215157194 , 0.0478426769 , 0.031245598 , 0.0680365139 , 0.0481072733) ,
  watts.relq = c(0.126589049 , 0.0486617633) ,
  wattsdec.relq = c(0.126589049 , 0.302583026 , 0.39816469 , 0.0201966785 , 0.0486617633 , 0.0478426769 , 0.101312441 , 0.0201762475) ,
  rich.relq = c(0.287296047 , 0.0431228993) ,
  fgt.relm = c(0.230676776 , 0.0228605103) ,
  fgtdec.relm = c(0.126199624 , 0.500369004 , 0.230676776 , 0.46101332 , 0.0933496903 , 0.0201294232 , 0.0371899067 , 0.0228605103 , 0.0442175482 , 0.0367224427) ,
  watts.relm = c(0.342846141 , 0.0442871597) ,
  wattsdec.relm = c(0.342846141 , 0.500369004 , 0.61806442 , 0.0671221881 , 0.0442871597 , 0.0371899067 , 0.0820382948 , 0.0263726081) ,
  rich.relm = c(0.169342348 , 0.0120376989)
)

test_that("estimates and standard errors are the stored ones" , {
  m <- quick_measures()
  expect_setequal(names(m) , names(stored))
  for (name in names(m)) {
    a <- m[[name]](~ y , quick_design())
    expect_equal(unname(c(coef(a) , as.matrix(SE(a)))) , stored[[name]] , tolerance = 1e-6 , info = name)
  }
})

test_that("domains, with subset() and svyby()" , {
  m <- quick_measures()
  d <- quick_design()
  s <- subset(d , ag == "old")
  expect_equal(nrow(s) , nrow(d))
  for (name in c("arpr" , "fgt.relq" , "gini" , "gini.eurostat" , "qsr")) {
    a <- m[[name]](~ y , s)
    b <- svyby(~ y , ~ ag , d , m[[name]] , covmat = TRUE)
    expect_equal(coef(b)[["old"]] , coef(a)[[1]] , info = name)
    expect_equal(as.numeric(SE(b))[2] , as.numeric(SE(a)) , info = name)
    expect_equal(as.numeric(diag(vcov(b))) , as.numeric(SE(b)) ^ 2 , info = name)
  }
  expect_error(m$arpr(~ y , subset(svydesign(~ 1 , weights = ~ pw , data = d$variables) , ag == "old")) , "convey_prep")
})

test_that("replicate weights" , {
  m <- quick_measures()
  d <- quick_design()
  # the jackknife has no random numbers. its standard errors are not good for quantiles, so
  # they are only compared with the variance of the replicates
  r <- convey_prep(as.svrepdesign(svydesign(~ dnum , weights = ~ pw , data = d$variables) , type = "JK1"))
  for (name in names(m)) {
    a <- m[[name]](~ y , r)
    expect_equal(as.numeric(coef(a)) , as.numeric(coef(m[[name]](~ y , d))) , info = name)
    if (grepl("dec|lorenz" , name)) next
    q <- m[[name]](~ y , r , return.replicates = TRUE)$replicates
    expect_equal(as.numeric(SE(a)) ^ 2 , as.numeric(svrVar(q , r$scale , r$rscales , mse = r$mse , coef = coef(a))) , info = name)
  }
})

test_that("missing incomes, several variables and the functions of survey" , {
  d <- update(quick_design() , z = ifelse(age > 90 , NA , y))
  d <- update(d , w = 2 * y + 10)
  for (name in c("gini" , "gini.eurostat")) {
    gini <- measures()[[name]]
    expect_true(is.na(coef(gini(~ z , d))) , info = name)
    expect_equal(coef(gini(~ z , d , na.rm = TRUE))[[1]] , coef(gini(~ y , subset(d , age <= 90)))[[1]] , info = name)
    a <- gini(~ y + w , d)
    z <- gini(~ y , d , linearized = TRUE)
    expect_equal(coef(a)[[1]] , coef(z)[[1]] , info = name)
    expect_equal(as.numeric(SE(a))[1] , as.numeric(SE(svytotal(as.numeric(attr(z , "linearized")) , d))) , info = name)
    expect_lt(as.numeric(SE(svycontrast(a , c(1 , -1)))) , sqrt(sum(as.numeric(SE(a)) ^ 2)))
    expect_output(print(z) , "gini")
  }
})

# estimates followed by standard errors, as above
test_that("svyafc() in a two-stage sample" , {
  d <- update(quick_design() , score = as.numeric(api00) , high = stype == "H" , none = awards == "No")
  dims <- function(score) multidimensional(list(score = score , high = TRUE , none = TRUE) , k = 2)
  a <- svyafc(dims(600) , d)
  expect_equal(unname(c(coef(a) , SE(a))) , c(0.304797048 , 0.7312348668 , 0.2228782288 , 0.0691347479 , 0.0272857861 , 0.0510358146) , tolerance = 1e-6)
  m <- svymean(~ poor , update(d , poor = 1 * ((score < 600) + high + none >= 2)))
  expect_equal(c(coef(a)[["H"]] , SE(a)[["H"]]) , c(coef(m)[[1]] , SE(m)[[1]]))
  r <- suppressWarnings(svyafc(dims(list(type_thresh = "relq" , percent = 0.9)) , d) , classes = "convey_experimental")
  expect_equal(unname(c(coef(r) , SE(r))) , c(0.304797048 , 0.7271993543 , 0.2216482165 , 0.0507947908 , 0.0272315027 , 0.0365470418) , tolerance = 1e-6)
  b <- svyby(formula(dims(600)) , ~ ag , d , svyafc , md = dims(600) , covmat = TRUE)
  expect_equal(unname(coef(b)[c(2 , 4 , 6)]) , unname(coef(svyafc(dims(600) , subset(d , ag == "old")))))
})
