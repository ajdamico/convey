skip_on_cran()

check_measure(
  svyarpt ,
  linearized = FALSE ,
  deff = FALSE ,
  tolerance = list(cv = 0.05 , cv.by = 0.1 , cv.domain = 0.05)
)

test_that("svyarpt works on unweighted designs" , expect_unweighted(svyarpt))

test_that("svyarpt matches vardpoor" , {
  skip_if_not_installed("vardpoor")
  v <- vardpoor_results(vardpoor::linarpt , percentage = 60 , order_quant = 50L)
  a <- svyarpt(~ eqincome , linearized_design() , quantiles = 0.5 , percent = 0.6)
  b <- svyby(~ eqincome , ~ hsize , linearized_design() , svyarpt , quantiles = 0.5 , percent = 0.6)
  expect_equal(as.numeric(coef(a)) , v$coef)
  expect_equal(as.numeric(SE(a)) , v$se)
  expect_equal(as.numeric(coef(b)) , v$coef.by)
  expect_equal(as.numeric(SE(b)) , v$se.by)
})

test_that("svyarpt is a multiple of the quantile" , {
  for (mse in c(FALSE , TRUE)) {
    design <- convey_prep(small_replicates(mse = mse))
    for (d in list(design , subset(design , age < 60))) {
      q <- svyiqalpha(~ y , d , alpha = 0.5 , return.replicates = TRUE)
      for (p in c(0.4 , 0.5 , 0.6 , 1)) {
        a <- svyarpt(~ y , d , percent = p , return.replicates = TRUE)
        expect_equal(as.numeric(coef(a)) , p * as.numeric(coef(q)))
        expect_equal(as.numeric(SE(a)) , p * as.numeric(SE(q)))
        expect_equal(as.numeric(a$replicates) , p * as.numeric(q$replicates))
      }
    }
  }
})
