skip_on_cran()

lines <- list(
  list(type_thresh = "abs" , abs_thresh = 7000) ,
  list(type_thresh = "relq" , percent = 0.6) ,
  list(type_thresh = "relm" , percent = 0.6)
)

for (line in lines) {
  for (g in 0:2)
    check_measure(
      svyfgt ,
      args = c(list(g = g) , line) ,
      tolerance = list(se.by = 0.2 , cv.domain = 0.5)
    )

  test_that(paste("svyfgt works on unweighted designs -" , line$type_thresh) , {
    for (g in 0:2) do.call(expect_unweighted , c(list(svyfgt , g = g) , line))
  })
}

test_that("the poverty rate of svyfgt matches vardpoor" , {
  skip_if_not_installed("vardpoor")
  v <- vardpoor_results(vardpoor::linarpr , percentage = 60 , order_quant = 50L)
  line <- list(g = 0 , type_thresh = "relq" , quantiles = 0.5 , percent = 0.6)
  a <- do.call(svyfgt , c(list(~ eqincome , linearized_design()) , line))
  b <- do.call(svyby , c(list(~ eqincome , ~ hsize , linearized_design() , svyfgt) , line))
  expect_equal(100 * as.numeric(coef(a)) , v$coef)
  expect_equal(100 * as.numeric(coef(b)) , v$coef.by)
  skip("the standard errors differ on purpose: see issue 372 of ajdamico/convey")
  expect_equal(100 * as.numeric(SE(a)) , v$se)
  expect_equal(100 * as.numeric(SE(b)) , v$se.by)
})

test_that("the poverty rate of svyfgt is svyarpr" , {
  for (design in list(linearized_design() , replicate_design())) {
    a <- svyfgt(~ eqincome , design , g = 0 , type_thresh = "relq")
    expect_same_estimates(a , svyarpr(~ eqincome , design))
  }
})

test_that("svyfgt with an income that is infinite" , {
  x <- small_data()
  x$inf <- replace(x$y , which.max(x$y) , Inf)
  for (d in lapply(list(small_design(x) , small_replicates(small_design(x))) , convey_prep)) for (g in 0:2) {
    # the person is not poor, and has no gap
    expect_same_estimates(svyfgt(~ inf , d , g = g , abs_thresh = 11000) , svyfgt(~ y , d , g = g , abs_thresh = 11000))
    expect_same_estimates(svywatts(~ inf , d , abs_thresh = 11000) , svywatts(~ y , d , abs_thresh = 11000))
  }
})
