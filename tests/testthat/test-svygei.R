skip_on_cran()

for (epsilon in c(0 , 0.5 , 2))
  check_measure(
    svygei ,
    args = list(epsilon = epsilon) ,
    keep = quote(eqincome > 0) ,
    tolerance = list(cv = 0.2 , se.by = 0.2 , cv.domain = 0.05)
  )
check_measure(
  svygei ,
  args = list(epsilon = 1) ,
  keep = quote(eqincome > 0) ,
  tolerance = list(cv = 0.2 , se = 0.05 , se.by = 0.1 , cv.domain = 0.05)
)

test_that("svygei works on unweighted designs" , {
  for (epsilon in c(0 , 0.5 , 1 , 2)) expect_unweighted(svygei , epsilon = epsilon)
})

test_that("svygei needs positive incomes" , {
  for (epsilon in c(0 , 0.5 , 1 , 2)) expect_error(svygei(~ eqincome , linearized_design() , epsilon = epsilon))
})
