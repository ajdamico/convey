skip_on_cran()

for (epsilon in c(0 , 0.5 , 2))
  check_measure(
    svygei ,
    args = list(epsilon = epsilon) ,
    keep = quote(eqincome > 0) ,
    tolerance = list(cv = 0.2 , se.by = 0.2 , cv.domain = 0.05)
  )
check_measure(
  svygei ,
  args = list(epsilon = 1) ,
  keep = quote(eqincome > 0) ,
  tolerance = list(cv = 0.2 , se = 0.05 , se.by = 0.1 , cv.domain = 0.05)
)

test_that("svygei works on unweighted designs" , {
  for (epsilon in c(0 , 0.5 , 1 , 2)) expect_unweighted(svygei , epsilon = epsilon)
})

test_that("svygei needs positive incomes" , {
  for (epsilon in c(0 , 0.5 , 1 , 2)) expect_error(svygei(~ eqincome , linearized_design() , epsilon = epsilon))
})

# equations 2 to 4 (the index) and 7 to 9 (the linearized variable) of Biewen and Jenkins (2003)
gei_by_hand <- function(y , w , epsilon) {
  N <- sum(w)
  Y <- sum(w * y)
  if (epsilon == 0) {
    L <- sum(w * log(y))
    index <- log(Y / N) - L / N
    lin <- y / Y - 1 / N - log(y) / N + L / N ^ 2
  } else if (epsilon == 1) {
    M <- sum(w * y * log(y))
    index <- M / Y - log(Y / N)
    lin <- y * log(y) / Y - M * y / Y ^ 2 - y / Y + 1 / N
  } else {
    A <- sum(w * y ^ epsilon)
    R <- N ^ (epsilon - 1) * Y ^ -epsilon * A
    index <- (R - 1) / (epsilon * (epsilon - 1))
    lin <- R / (epsilon * (epsilon - 1)) * (y ^ epsilon / A - epsilon * y / Y + (epsilon - 1) / N)
  }
  list(index = index , lin = lin)
}

test_that("svygei matches the formulas of Biewen and Jenkins (2003)" , {
  x <- small_data()
  for (d in small_prepared()[c("linearized" , "replicates")]) for (epsilon in c(-1 , 0 , 0.2 , 0.5 , 0.8 , 1 , 2)) {
    for (inside in list(rep(TRUE , nrow(x)) , x$age < 60)) {
      hand <- gei_by_hand(x$y[inside] , x$rb050[inside] , epsilon)
      a <- svygei(~ y , subset(d , inside) , epsilon = epsilon , linearized = TRUE)
      expect_equal(coef(a)[[1]] , hand$index , tolerance = 1e-10 , info = paste(epsilon))
      lin <- replace(numeric(nrow(x)) , inside , hand$lin)
      expect_same_scale(as.vector(attr(a , "linearized")) , lin , info = paste(epsilon))
    }
  }
})

test_that("svygei with values of epsilon close to 0 and to 1" , {
  for (d in small_prepared()[c("linearized" , "replicates")]) for (limit in 0:1) {
    gei <- function(epsilon) svygei(~ y , d , epsilon = epsilon , linearized = TRUE)
    exact <- gei(limit)
    # the first value is the one of seq(-0.3 , 0.3 , by = 0.1) that should be zero
    for (change in c(seq(-0.3 , 0.3 , by = 0.1)[4] , -1e-6 , -1e-9 , -1e-14 , 1e-14 , 1e-9 , 1e-6)) {
      a <- gei(limit + change)
      info <- paste(limit , change)
      expect_equal(coef(a)[[1]] , coef(exact)[[1]] , tolerance = 1e-5 , info = info)
      expect_equal(as.numeric(SE(a)) , as.numeric(SE(exact)) , tolerance = 1e-5 , info = info)
      expect_same_scale(as.vector(attr(a , "linearized")) , as.vector(attr(exact , "linearized")) , 1e-5 , info = info)
    }
  }
})

test_that("svygei does not depend on the unit of the incomes, also with a large epsilon" , {
  for (d in small_prepared()[c("linearized" , "replicates")]) for (epsilon in c(-20 , 0.5 , 20 , 70)) {
    a <- svygei(~ y , d , epsilon = epsilon)
    expect_true(is.finite(coef(a)) && is.finite(SE(a)) , info = paste(epsilon))
    expect_same_estimates(svygei(~ large , update(d , large = y * 1e6) , epsilon = epsilon) , a , info = paste(epsilon))
  }
})

test_that("svygei and svygeidec need one value of epsilon" , {
  for (d in small_prepared()[c("linearized" , "replicates")])
    for (epsilon in list(c(0 , 1) , NA , Inf , "1" , NULL)) {
      expect_error(svygei(~ y , d , epsilon = epsilon) , "epsilon= must be one number")
      expect_error(svygeidec(~ y , ~ ag , d , epsilon = epsilon) , "epsilon= must be one number")
    }
})
