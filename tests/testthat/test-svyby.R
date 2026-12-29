skip_on_cran()

m <- measures()

test_that("covariances between domains, for every function and design" , {
  for (k in names(small_prepared())) for (name in names(m)) {
    d <- small_prepared()[[k]]
    info <- paste(k , name)
    b0 <- svyby(~ y , ~ db040 , d , m[[name]])
    b1 <- svyby(~ y , ~ db040 , d , m[[name]] , covmat = TRUE)
    expect_equal(coef(b0) , coef(b1) , info = info)
    expect_same_scale(as.vector(diag(vcov(b1))) , as.vector(as.matrix(SE(b0))) ^ 2 , info = info)

    # contrast of two domains, from the influence functions or the replicates of each one
    parts <- lapply(c("Burgenland" , "Tyrol") , function(z) {
      one <- eval(bquote(subset(d , db040 == .(z))))
      if (has_replicates(d)) m[[name]](~ y , one , return.replicates = TRUE)
      else m[[name]](~ y , one , influence = TRUE)
    })
    first <- function(x) as.matrix(if (has_replicates(d)) x$replicates else attr(x , "influence"))[, 1]
    at <- c(by_domain(b1 , "db040" , "Burgenland")[1] , by_domain(b1 , "db040" , "Tyrol")[1])
    estimates <- vapply(parts , function(x) coef(x)[[1]] , 0)
    expect_equal(as.numeric(coef(b1)[at]) , estimates , info = info)
    hand <-
      if (has_replicates(d))
        svrVar(first(parts[[2]]) - first(parts[[1]]) , d$scale , d$rscales , mse = d$mse , coef = diff(estimates))
      else
        svyrecvar(first(parts[[2]]) - first(parts[[1]]) , d$cluster , d$strata , d$fpc , postStrata = d$postStrata)
    contrast <- replace(numeric(length(coef(b1))) , at , c(-1 , 1))
    expect_same_scale(as.vector(vcov(svycontrast(b1 , contrast))) , as.vector(hand) , 1e-8 , info = info)
  }
})

test_that("domains of two variables, and empty domains" , {
  s <- subset(small_prepared()$linearized , !(db040 == "Tyrol" & rb090 == "male"))
  for (drop in c(TRUE , FALSE)) {
    b <- svyby(~ y , ~ db040 + rb090 , s , svyarpr , covmat = TRUE , drop.empty.groups = drop)
    expect_equal(nrow(b) , if (drop) 7 else 8)
    expect_equal(as.vector(diag(vcov(b))) , as.vector(SE(b)) ^ 2)
  }
})

test_that("replicates with nobody from one of the domains" , {
  x <- with_seed(3 , data.frame(
    y = rlnorm(120 , 7 , 0.6) , w = 10 , cl = 1:120 , sex = factor(rep(c("male" , "female") , 60)) ,
    g = factor(rep(c("few" , "many" , "more") , c(2 , 58 , 60)))
  ))
  for (mse in c(FALSE , TRUE)) {
    d <- with_seed(4 , as.svrepdesign(svydesign(~ cl , weights = ~ w , data = x) , type = "bootstrap" , replicates = 60 , mse = mse))
    d <- convey_prep(d)
    m <- list(
      gini = svygini ,
      # these ones have a standard error also for the small domain
      gpg = function(...) svygpg(... , sex = ~ sex) ,
      lorenz = function(...) svylorenz(... , quantiles = c(0.2 , 0.5) , plot = FALSE) ,
      # more than one estimate, and a relative threshold
      fgtdec = function(...) svyfgtdec(... , g = 2 , abs_thresh = 2500) ,
      arpr = svyarpr
    )
    for (name in names(m)) {
      # survey would use fewer replicates for the covariances than for the standard errors
      expect_error(suppressWarnings(svyby(~ y , ~ g , d , m[[name]] , covmat = TRUE)) , "do not exist in all the replicates" , info = name)
      a <- suppressWarnings(svyby(~ y , ~ g , d , m[[name]]))
      expect_warning(b <- svyby(~ y , ~ g , subset(d , g != "few") , m[[name]] , covmat = TRUE) , NA)
      # the other domains use all the replicates
      expect_equal(as.numeric(as.matrix(SE(a))[-1 ,]) , as.numeric(as.matrix(SE(b))) , info = name)
      expect_equal(unname(diag(vcov(b))) , as.numeric(as.matrix(SE(b))) ^ 2 , info = name)
    }
    expect_true(is.na(SE(svyby(~ y , ~ g , d , svygini))[1]))
  }

  # one of the domains is empty in each replicate
  d <- convey_prep(as.svrepdesign(svydesign(~ g , weights = ~ w , data = x) , type = "JK1"))
  expect_error(svyby(~ y , ~ g , d , svygini , covmat = TRUE) , "All replicates contained NAs")
  a <- svyby(~ y , ~ g , d , svygini)
  expect_true(all(is.na(SE(a))) && all(is.finite(coef(a))))
})

test_that("influence functions with the rows of the domain only" , {
  own <- function(formula , design , ...) svymean(formula , design , ...)
  expect_error(svyby(~ y , ~ rb090 , small_prepared()$linearized , own , covmat = TRUE) , "one row for each row of the full sample")
})
