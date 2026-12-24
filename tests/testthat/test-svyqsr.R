skip_on_cran()

for (keep in list(NULL , quote(eqincome > 0)))
  check_measure(
    svyqsr ,
    keep = keep ,
    tolerance = list(cv = 0.2 , se = 0.05 , se.by = 0.1 , cv.domain = 0.05)
  )

test_that("svyqsr works on unweighted designs" , expect_unweighted(svyqsr))

test_that("svyqsr matches vardpoor" , {
  skip_if_not_installed("vardpoor")
  v <- vardpoor_results(vardpoor::linqsr)
  a <- svyqsr(~ eqincome , linearized_design())
  b <- svyby(~ eqincome , ~ hsize , linearized_design() , svyqsr)
  expect_equal(as.numeric(coef(a)) , v$coef)
  expect_equal(as.numeric(SE(a)) , v$se)
  expect_equal(as.numeric(coef(b)) , v$coef.by)
  expect_equal(as.numeric(SE(b)) , v$se.by)
})
