skip_on_cran()

check_measure(
  svyiqalpha ,
  args = list(alpha = 0.2) ,
  linearized = FALSE ,
  deff = FALSE ,
  tolerance = list(cv = 0.05 , cv.by = 0.1 , cv.domain = 0.05)
)

test_that("svyiqalpha works on unweighted designs" , expect_unweighted(svyiqalpha , alpha = 0.2))

test_that("svyiqalpha matches vardpoor" , {
  skip_if_not_installed("vardpoor")
  # the quantile is the poverty threshold at 100% of it
  for (p in c(0.2 , 0.5 , 0.8)) {
    v <- vardpoor_results(vardpoor::linarpt , percentage = 100 , order_quant = 100 * p)
    a <- svyiqalpha(~ eqincome , linearized_design() , alpha = p)
    expect_equal(as.numeric(coef(a)) , v$coef)
    expect_equal(as.numeric(SE(a)) , v$se)
  }
})
