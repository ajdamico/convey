skip_on_cran()

check_measure(
  svyisq ,
  args = list(alpha = 0.2) ,
  tolerance = list(cv = 0.05 , cv.by = 0.1 , se.by = 0.2 , cv.domain = 0.05)
)
check_measure(
  svyisq ,
  args = list(alpha = 0.2) ,
  keep = quote(eqincome > 0) ,
  tolerance = list(cv = 0.05 , cv.by = 0.1 , se.by = 0.2 , cv.domain = 0.05)
)

test_that("svyisq works on unweighted designs" , expect_unweighted(svyisq , alpha = 0.2 , deff = TRUE))

test_that("svyisq returns the quantile" , {
  for (design in list(linearized_design() , replicate_design())) {
    a <- svyisq(~ eqincome , design , alpha = 0.2 , quantile = TRUE)
    q <- svyiqalpha(~ eqincome , design , alpha = 0.2)
    expect_equal(as.numeric(attr(a , "quantile")) , as.numeric(coef(q)))
  }
})
