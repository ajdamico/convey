skip_on_cran()

dec <-
  check_measure(
    svyjdivdec ,
    args = list(subgroup = ~ db040) ,
    keep = quote(eqincome > 0) ,
    by = "rb090" ,
    domain = "male" ,
    tolerance = list(se.by = 0.05 , cv.domain = 0.2)
  )
check_total(dec , svyjdiv , keep = quote(eqincome > 0) , by = "rb090")
check_measure(
  svyjdivdec ,
  args = list(subgroup = ~ rb090) ,
  keep = quote(eqincome > 0) ,
  by = "db040" ,
  domain = "Vienna" ,
  tolerance = list(cv.domain = 0.5)
)

test_that("svyjdivdec works on unweighted designs" , expect_unweighted(svyjdivdec , subgroup = ~ stype))

test_that("the components of svyjdivdec add up" , {
  a <- svyjdivdec(~ eqincome , subset(linearized_design() , eqincome > 0) , subgroup = ~ db040)
  expect_equal(coef(a)[[1]] , coef(a)[[2]] + coef(a)[[3]])
})
