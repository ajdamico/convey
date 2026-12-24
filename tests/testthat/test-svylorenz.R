skip_on_cran()

# the curve is close to 0 at the quantile 0.1, which is where the tolerances are taken from
check_measure(
  svylorenz ,
  args = list(plot = FALSE) ,
  keep = quote(eqincome > 0) ,
  by = "rb090" ,
  domain = "male" ,
  tolerance = list(cv = 0.0068 , se.by = 0.0072 , cv.domain = 0.05)
)

test_that("svylorenz works on unweighted designs" , expect_unweighted(svylorenz , plot = FALSE))

test_that("svylorenz draws the curve in domains" , {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  design <- small_prepared()$linearized
  a <- svyby(~ y , ~ db040 , design , svylorenz , quantiles = c(0.25 , 0.5))
  b <- svyby(~ y , ~ db040 , design , svylorenz , quantiles = c(0.25 , 0.5) , plot = FALSE)
  expect_equal(coef(a) , coef(b))
  expect_equal(SE(a) , SE(b))
})
