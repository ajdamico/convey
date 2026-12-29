skip_on_cran()

for (estimator in c("osier" , "eurostat")) for (keep in list(NULL , quote(eqincome > 0)))
  check_measure(
    svygini ,
    args = list(estimator = estimator) ,
    keep = keep ,
    compared = 7 ,
    tolerance = list(cv = 0.05 , cv.by = 0.1 , se.by = 0.2 , cv.domain = 0.05)
  )

test_that("svygini works on unweighted designs" , {
  expect_unweighted(svygini)
  expect_unweighted(svygini , estimator = "eurostat")
})

# vardpoor has only the estimator of Osier (2009), the default
test_that("svygini matches vardpoor" , {
  skip_if_not_installed("vardpoor")
  v <- vardpoor_results(vardpoor::lingini)
  a <- svygini(~ eqincome , linearized_design())
  b <- svyby(~ eqincome , ~ hsize , linearized_design() , svygini)
  expect_equal(100 * as.numeric(coef(a)) , v$coef)
  expect_equal(100 * as.numeric(SE(a)) , v$se)
  expect_equal(100 * as.numeric(coef(b)) , v$coef.by)
  expect_equal(100 * as.numeric(SE(b)) , v$se.by)
})
