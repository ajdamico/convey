skip_on_cran()

test_that("results are the ones of version 1.0.1 - poststratified designs" , {
  expect_reference("lin.ps")
})
