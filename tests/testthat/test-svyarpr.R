skip_on_cran()

check_measure(
  svyarpr ,
  args = list(quantiles = 0.5 , percent = 0.6) ,
  linearized = FALSE ,
  deff = FALSE ,
  tolerance = list(cv = 0.05 , se.by = 0.05 , cv.domain = 0.05)
)

test_that("svyarpr works on unweighted designs" , expect_unweighted(svyarpr))

test_that("svyarpr matches vardpoor" , {
  skip_if_not_installed("vardpoor")
  v <- vardpoor_results(vardpoor::linarpr , percentage = 60 , order_quant = 50L)
  a <- svyarpr(~ eqincome , linearized_design() , quantiles = 0.5 , percent = 0.6)
  b <- svyby(~ eqincome , ~ hsize , linearized_design() , svyarpr , quantiles = 0.5 , percent = 0.6)
  expect_equal(100 * as.numeric(coef(a)) , v$coef)
  expect_equal(100 * as.numeric(coef(b)) , v$coef.by)
  skip("the standard errors differ on purpose: see issue 372 of ajdamico/convey")
  expect_equal(100 * as.numeric(SE(a)) , v$se)
  expect_equal(100 * as.numeric(SE(b)) , v$se.by)
})
