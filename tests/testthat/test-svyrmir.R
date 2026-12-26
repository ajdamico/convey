skip_on_cran()

check_measure(
  svyrmir ,
  args = list(age = ~ age) ,
  keep.by = quote(hsize < 8) ,
  linearized = FALSE ,
  deff = FALSE ,
  tolerance = list(se = 0.05 , se.by = 0.1 , cv.domain = 0.05)
)

test_that("svyrmir works on unweighted designs" , expect_unweighted(svyrmir , age = ~ emer))

test_that("svyrmir matches vardpoor" , {
  skip_if_not_installed("vardpoor")
  v <- vardpoor_results(vardpoor::linrmir , age = "age" , order_quant = 50L)
  a <- svyrmir(~ eqincome , linearized_design() , age = ~ age , agelim = 65)
  b <- svyby(~ eqincome , ~ hsize , linearized_design() , svyrmir , age = ~ age , agelim = 65)
  expect_equal(as.numeric(coef(a)) , v$coef)
  expect_equal(as.numeric(SE(a)) , v$se)
  expect_equal(as.numeric(coef(b)) , v$coef.by)
  # the standard errors of domains differ: the packages use other densities
})

test_that("missing ages" , {
  x <- small_data()
  x$age.na <- replace(x$age , 7 , NA)
  rmir <- function(d , ...) svyrmir(~ y , d , age = ~ age.na , agelim = 50 , ...)
  for (d in list(convey_prep(small_design(x)) , small_design(x) , convey_prep(small_replicates(small_design(x))))) {
    a <- rmir(d , med_old = TRUE , med_young = TRUE , linearized = TRUE)
    expect_true(is.na(coef(a)))
    expect_true(is.na(SE(a)))
    expect_true(is.na(attr(a , "med_old")) && is.na(attr(a , "med_young")))
    expect_true(all(is.na(attr(a , "linearized"))))
    b <- svyrmir(~ y , subset(d , !is.na(age.na)) , age = ~ age , agelim = 50)
    expect_finite(b)
    expect_same_estimates(rmir(d , na.rm = TRUE) , b)
    # an age that is missing outside the domain does not matter
    expect_same_estimates(rmir(subset(d , hsize != x$hsize[7])) , svyrmir(~ y , subset(d , hsize != x$hsize[7]) , age = ~ age , agelim = 50))
  }
  # only the domain of this person is missing
  d <- convey_prep(small_design(x))
  a <- svyby(~ y , ~ rb090 , d , svyrmir , age = ~ age.na , agelim = 50 , covmat = TRUE)
  b <- svyby(~ y , ~ rb090 , d , svyrmir , age = ~ age , agelim = 50 , covmat = TRUE)
  other <- as.character(a$rb090) != as.character(x$rb090[7])
  expect_equal(unname(is.na(coef(a))) , !other)
  expect_equal(coef(a)[other] , coef(b)[other])
  expect_equal(vcov(a)[other , other] , vcov(b)[other , other])
})
