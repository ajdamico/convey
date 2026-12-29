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
    g = factor(rep(c("few" , "many" , "more") , c(2 , 58 , 60)) , levels = c("empty" , "few" , "many" , "more"))
  ))
  for (mse in c(FALSE , TRUE)) {
    d <- with_seed(4 , as.svrepdesign(svydesign(~ cl , weights = ~ w , data = x) , type = "bootstrap" , replicates = 60 , mse = mse))
    d <- convey_prep(d)
    nobody <- sum(colSums(weights(d , "analysis")[x$g == "few" ,]) == 0)
    expect_gt(nobody , 0)
    expect_lt(nobody , 20)
    m <- list(
      gini = svygini ,
      fgt = function(...) svyfgt(... , g = 1 , abs_thresh = 1200) ,
      two = function(formula , ...) svyfgtdec(formula , ... , g = 2 , abs_thresh = 2500) ,
      arpr = svyarpr
    )
    for (name in names(m)) {
      info <- paste(mse , name)
      expect_no_warning(a <- svyby(~ y , ~ g , d , m[[name]] , covmat = TRUE))
      v <- unname(vcov(a))
      se <- as.vector(as.matrix(SE(a)))
      expect_true(anyNA(se) && !all(is.na(se)) , info = info)
      # the variances are the squares of the standard errors, also if they are missing
      expect_equal(diag(v) , se ^ 2 , info = info)
      expect_equal(is.na(v) , outer(is.na(se) , is.na(se) , "|") , info = info)
      # the other domains use all the replicates, as they do without this domain
      others <- which(rep(a$g != "few" , length(se) / nrow(a)))
      b <- svyby(~ y , ~ g , subset(d , g != "few") , m[[name]] , covmat = TRUE)
      expect_equal(v[others , others] , unname(vcov(b)) , info = info)
      # with a row for the empty domain
      b <- svyby(~ y , ~ g , d , m[[name]] , covmat = TRUE , drop.empty.groups = FALSE)
      full <- which(rep(b$g != "empty" , length(se) / nrow(a)))
      expect_equal(unname(vcov(b))[full , full] , v , info = info)
      expect_true(all(is.na(vcov(b)[-full ,])) , info = info)
    }
    # the replicates are returned only if asked for, and are missing there
    expect_null(attr(a , "replicates"))
    a <- svyby(~ y , ~ g , d , svygini , covmat = TRUE , return.replicates = TRUE)
    expect_equal(colSums(is.na(attr(a , "replicates"))) , c(few = nobody , many = 0 , more = 0))
    a <- svyby(~ y , ~ g , d , svygini , return.replicates = TRUE)
    expect_equal(colSums(is.na(attr(a , "replicates"))) , c(few = nobody , many = 0 , more = 0))

    # svygpg() leaves out the replicates without women or men
    a <- suppressWarnings(svyby(~ y , ~ g , d , svygpg , sex = ~ sex , covmat = TRUE))
    expect_true(all(is.finite(vcov(a))))
    expect_equal(unname(diag(vcov(a))) , unname(SE(a)) ^ 2)
    r <- suppressWarnings(svyby(~ y , ~ g , d , svygpg , sex = ~ sex , return.replicates = TRUE))
    r <- attr(r , "replicates")
    use <- !is.na(r[, "few"])
    expect_lt(sum(use) , 60)
    center <- if (mse) coef(a)[c("few" , "many")] else colMeans(r[use , c("few" , "many")])
    byhand <- d$scale * sum((d$rscales * (r[, "few"] - center[1]) * (r[, "many"] - center[2]))[use])
    expect_equal(vcov(a)["few" , "many"] , byhand)
    expect_equal(vcov(a)["many" , "few"] , byhand)
    # also with a row for the empty domain
    b <- suppressWarnings(svyby(~ y , ~ g , d , svygpg , sex = ~ sex , covmat = TRUE , drop.empty.groups = FALSE))
    expect_equal(vcov(b)[c("few" , "many" , "more") , c("few" , "many" , "more")] , vcov(a))
    expect_true(all(is.na(vcov(b)["empty" ,])))
  }

  # one of the domains is empty in each replicate
  d <- convey_prep(as.svrepdesign(svydesign(~ g , weights = ~ w , data = x) , type = "JK1"))
  a <- svyby(~ y , ~ g , d , svygini , covmat = TRUE)
  expect_true(all(is.na(vcov(a))) && all(is.na(SE(a))) && all(is.finite(coef(a))))
})

test_that("influence functions with the rows of the domain only" , {
  own <- function(formula , design , ...) svymean(formula , design , ...)
  expect_error(svyby(~ y , ~ rb090 , small_prepared()$linearized , own , covmat = TRUE) , "one row for each row of the full sample")
})
