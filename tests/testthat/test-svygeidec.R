skip_on_cran()

for (epsilon in c(0 , 0.5 , 1 , 2)) {
  dec <-
    check_measure(
      svygeidec ,
      args = list(subgroup = ~ db040 , epsilon = epsilon) ,
      keep = quote(eqincome > 0) ,
      by = "rb090" ,
      domain = "male" ,
      tolerance = list(se.by = 0.05 , cv.domain = 0.2)
    )
  check_total(dec , svygei , args = list(epsilon = epsilon) , keep = quote(eqincome > 0) , by = "rb090")
}
check_measure(
  svygeidec ,
  args = list(subgroup = ~ rb090) ,
  keep = quote(eqincome > 0) ,
  by = "db040" ,
  domain = "Vienna" ,
  tolerance = list(cv.domain = 0.5)
)

test_that("svygeidec works on unweighted designs" , expect_unweighted(svygeidec , subgroup = ~ stype))

test_that("svygeidec needs positive incomes" , {
  expect_error(svygeidec(~ eqincome , linearized_design() , subgroup = ~ db040 , epsilon = 1))
})

test_that("the components of svygeidec add up" , {
  a <- svygeidec(~ eqincome , subset(linearized_design() , eqincome > 0) , subgroup = ~ db040)
  expect_equal(coef(a)[[1]] , coef(a)[[2]] + coef(a)[[3]])
})
