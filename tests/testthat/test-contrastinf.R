# contrastinf(): the value of a function of estimates, and its linearized variable

skip_on_cran()

lin <- with_seed(1 , matrix(rnorm(30) , 10 , 3))
estimates <- function(names) stats::setNames(lapply(1:3 , function(i) list(value = i + 1 , lin = lin[, i])) , names)
# a * b / c , with the derivatives by hand
expected <- list(value = 1.5 , lin = matrix(lin %*% c(3 / 4 , 2 / 4 , -6 / 16)))

test_that("the value and the linearized variable" , {
  expect_equal(contrastinf(quote(a * b / z) , estimates(c("a" , "b" , "z"))) , expected)
  # one estimate has the name of a function that the code of the derivatives uses
  expect_equal(contrastinf(quote(a * b / c) , estimates(c("a" , "b" , "c"))) , expected)
  expect_equal(contrastinf(quote(list * array / c) , estimates(c("list" , "array" , "c"))) , expected)
})

test_that("one expression, also inside a list" , {
  e <- estimates(c("a" , "b" , "z"))
  expect_equal(contrastinf(list(contrast = quote(a * b / z)) , e) , expected)
  expect_equal(contrastinf(list(other = quote(a * b / z)) , e) , expected)
  expect_equal(contrastinf(list(quote(a * b / z)) , e) , expected)
  expect_equal(contrastinf(expression(a * b / z) , e) , expected)
  expect_error(contrastinf(list(contrast = quote(a / b) , other = quote(a * b)) , e) , "only one expression")
  expect_error(contrastinf(expression(a / b , a * b) , e) , "only one expression")
})
