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
