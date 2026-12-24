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
