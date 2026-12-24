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
