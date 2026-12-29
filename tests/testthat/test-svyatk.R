skip_on_cran()

for (epsilon in c(0.5 , 2))
  check_measure(
    svyatk ,
    args = list(epsilon = epsilon) ,
    keep = quote(eqincome > 0) ,
    tolerance = list(cv = 0.2 , se.by = 0.2 , cv.domain = 0.05)
  )
check_measure(
  svyatk ,
  args = list(epsilon = 1) ,
  keep = quote(eqincome > 0) ,
  compared = 7 ,
  tolerance = list(cv = 0.05 , cv.by = 0.1 , se.by = 0.2 , cv.domain = 0.05)
)

test_that("svyatk works on unweighted designs" , {
  for (epsilon in c(0.5 , 1 , 2)) expect_unweighted(svyatk , epsilon = epsilon)
})

test_that("svyatk needs positive incomes" , {
  for (epsilon in c(0.5 , 1 , 2)) expect_error(svyatk(~ eqincome , linearized_design() , epsilon = epsilon))
})

test_that("svyatk matches the function calcAtkinson of the package IC2 (1.0-1)" , {
  atkinson <- function(x , w , epsilon) {
    w <- w / sum(w)
    m <- sum(w * x)
    if (epsilon == 1) 1 - prod(exp(w * log(x))) / m
    else 1 - sum(w * (x / m) ^ (1 - epsilon)) ^ (1 / (1 - epsilon))
  }
  x <- subset(eusilc_data() , eqincome > 0)
  design <- subset(linearized_design() , eqincome > 0)
  for (epsilon in c(0.5 , 1 , 2)) {
    a <- svyatk(~ eqincome , design , epsilon = epsilon)
    b <- svyby(~ eqincome , ~ hsize , design , svyatk , epsilon = epsilon)
    expect_equal(as.numeric(coef(a)) , atkinson(x$eqincome , x$rb050 , epsilon))
    hand <- vapply(split(x , x$hsize) , function(z) atkinson(z$eqincome , z$rb050 , epsilon) , 0)
    expect_equal(as.numeric(coef(b)) , as.numeric(hand))
  }
})

test_that("svyatk with values of epsilon close to 1" , {
  # the index and its linearized variable are continuous in epsilon
  for (d in list(linearized_design() , replicate_design())) {
    d <- subset(d , eqincome > 0)
    atk <- function(epsilon) svyatk(~ eqincome , d , epsilon = epsilon , linearized = TRUE)
    one <- atk(1)
    for (change in c(-1e-6 , -1e-9 , -1e-14 , 1e-14 , 1e-9 , 1e-6)) {
      a <- atk(1 + change)
      expect_equal(coef(a)[[1]] , coef(one)[[1]] , tolerance = 1e-5 , info = paste(change))
      expect_equal(as.numeric(SE(a)) , as.numeric(SE(one)) , tolerance = 1e-5 , info = paste(change))
      expect_same_scale(as.vector(attr(a , "linearized")) , as.vector(attr(one , "linearized")) , 1e-5 , info = paste(change))
    }
    # the index increases with epsilon
    values <- vapply(c(0.95 , 0.98 , 0.99 , 1 , 1.01 , 1.02 , 1.05) , function(epsilon) coef(atk(epsilon))[[1]] , 0)
    expect_true(all(diff(values) > 0))
  }
})

test_that("svyatk does not depend on the scale of the incomes or of the weights" , {
  x <- small_data()
  x$large <- x$y * 1e6
  x$small <- x$rb050 / sum(x$rb050)
  d <- small_design(x)
  s <- svydesign(ids = ~ rb030 , strata = ~ db040 , weights = ~ small , data = x)
  for (epsilon in c(0.5 , 0.99 , 1 , 1.01 , 2 , 40)) {
    a <- svyatk(~ y , d , epsilon = epsilon)
    expect_true(is.finite(coef(a)) && is.finite(SE(a)) , info = paste(epsilon))
    expect_same_estimates(svyatk(~ large , d , epsilon = epsilon) , a , info = paste(epsilon))
    expect_same_estimates(svyatk(~ y , s , epsilon = epsilon) , a , info = paste(epsilon))
  }
})

test_that("the rows outside the domain do not matter in svyatk , also with a large epsilon" , {
  x <- small_data()
  inside <- x$age < 60
  for (epsilon in c(0.5 , 0.99 , 2 , 20 , 100)) {
    a <- svyatk(~ y , subset(small_prepared()$linearized , age < 60) , epsilon = epsilon , linearized = TRUE)
    b <- svyatk(~ y , small_design(x[inside ,]) , epsilon = epsilon , linearized = TRUE)
    lin <- as.vector(attr(a , "linearized"))
    expect_true(all(is.finite(lin)) , info = paste(epsilon))
    expect_equal(coef(a)[[1]] , coef(b)[[1]] , info = paste(epsilon))
    expect_same_scale(lin[inside] , as.vector(attr(b , "linearized")) , info = paste(epsilon))
  }
})

test_that("svyatk needs one positive epsilon, however it is given" , {
  for (d in small_prepared()[c("linearized" , "replicates")]) {
    expect_error(svyatk(~ y , d , -1) , "epsilon= must be positive")
    expect_error(svyatk(~ y , d , eps = -1) , "epsilon= must be positive")
    for (epsilon in list(0 , -1 , c(0.5 , 1) , NA , Inf , "1" , NULL))
      expect_error(svyatk(~ y , d , epsilon = epsilon) , "epsilon= must be positive")
  }
})
