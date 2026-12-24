skip_on_cran()

check_measure(
  svyrmpg ,
  keep.by = quote(hsize < 8) ,
  linearized = FALSE ,
  deff = FALSE ,
  tolerance = list(cv.domain = 0.05)
)

test_that("svyrmpg works on unweighted designs" , {
  expect_warning(a <- svyrmpg(~ api00 , unweighted_design()) , "zero records in the set of poor people")
  expect_identical(as.numeric(coef(a)) , NA_real_)
  a <- svyrmpg(~ api00 , unweighted_design() , percent = 1)
  expect_equal(as.numeric(SE(a)) , 0.0172573 , tolerance = 1e-6)
})

test_that("svyrmpg matches vardpoor" , {
  skip_if_not_installed("vardpoor")
  v <- vardpoor_results(vardpoor::linrmpg , percentage = 60 , order_quant = 50L)
  a <- svyrmpg(~ eqincome , linearized_design() , 0.5 , 0.6)
  b <- svyby(~ eqincome , ~ hsize , subset(linearized_design() , hsize < 8) , svyrmpg)
  expect_equal(100 * as.numeric(coef(a)) , v$coef)
  expect_equal(100 * as.numeric(SE(a)) , v$se)
  expect_equal(100 * as.numeric(coef(b)) , v$coef.by[1:7])
  # there are no poor in the other domains
  expect_equal(v$coef.by[8:9] , c(NA_real_ , NA_real_))
  expect_equal(v$se.by[8:9] , c(0 , 0))
  skip("the standard errors of domains differ: the packages use other densities")
  expect_equal(100 * as.numeric(SE(b)) , v$se.by[1:7])
})
