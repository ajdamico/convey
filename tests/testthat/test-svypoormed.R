skip_on_cran()

check_measure(
  svypoormed ,
  keep.by = quote(hsize < 8) ,
  linearized = FALSE ,
  deff = FALSE ,
  tolerance = list(cv = 0.05 , cv.by = 0.1 , cv.domain = 0.05)
)

test_that("svypoormed works on unweighted designs" , {
  expect_warning(a <- svypoormed(~ api00 , unweighted_design()) , "zero records in the set of poor people")
  expect_identical(as.numeric(coef(a)) , NA_real_)
  a <- svypoormed(~ api00 , unweighted_design() , percent = 1)
  expect_equal(as.numeric(SE(a)) , 13.55642)
})

test_that("svypoormed matches vardpoor" , {
  skip_if_not_installed("vardpoor")
  v <- vardpoor_results(vardpoor::linpoormed , percentage = 60 , order_quant = 50L)
  a <- svypoormed(~ eqincome , linearized_design() , 0.5 , 0.6)
  b <- svyby(~ eqincome , ~ hsize , subset(linearized_design() , hsize < 8) , svypoormed)
  expect_equal(as.numeric(coef(a)) , v$coef)
  expect_equal(as.numeric(SE(a)) , v$se)
  expect_equal(as.numeric(coef(b)) , v$coef.by[1:7])
  # there are no poor in the other domains
  expect_identical(v$coef.by[8:9] , c(NA_real_ , NA_real_))
  expect_identical(v$se.by[8:9] , c(0 , 0))
  skip("the standard errors of domains differ: the packages use other densities")
  expect_equal(as.numeric(SE(b)) , v$se.by[1:7])
})

test_that("the poor of a domain have incomes of zero" , {
  x <- small_data()
  x$zero <- ifelse(x$age < 20 , ifelse(seq_len(nrow(x)) %% 3 == 0 , 0 , 50000) , x$y)
  d <- small_design(x)
  designs <- lapply(list(linearized = d , replicates = small_replicates(d)) , function(d) subset(convey_prep(d) , age < 20))
  for (k in names(designs)) {
    a <- without_warning(svypoormed(~ zero , designs[[k]]) , "incomes of zero")
    b <- without_warning(svyrmpg(~ zero , designs[[k]]) , "incomes of zero")
    expect_identical(as.numeric(coef(a)) , 0)
    expect_identical(as.numeric(coef(b)) , 1)
    expect_identical(is.na(as.numeric(c(SE(a) , SE(b)))) , rep(k == "linearized" , 2))
  }
  expect_warning(svypoormed(~ zero , designs$linearized) , "incomes of zero")
  expect_warning(svyrmpg(~ zero , designs$linearized) , "incomes of zero")
  # the gap is not defined if the threshold is zero
  for (d in designs) {
    d <- update(d , nothing = 0)
    expect_identical(as.numeric(coef(without_warning(svyrmpg(~ nothing , d) , "incomes of zero"))) , NA_real_)
  }
})
