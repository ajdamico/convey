skip_on_cran()

j <-
  check_measure(
    svyjdiv ,
    keep = quote(eqincome > 0) ,
    tolerance = list(cv = 0.2 , se = 0.05 , se.by = 0.1 , cv.domain = 0.05)
  )

test_that("svyjdiv works on unweighted designs" , expect_unweighted(svyjdiv))

test_that("svyjdiv needs positive incomes" , expect_error(svyjdiv(~ eqincome , linearized_design())))

test_that("the J-divergence is the sum of the generalized entropies of 0 and 1" , {
  for (x in c("linearized" , "replicates")) {
    a <- j[[x]]$full
    design <- subset(if (x == "linearized") linearized_design() else replicate_design() , eqincome > 0)
    parts <- lapply(0:1 , function(e) svygei(~ eqincome , design , epsilon = e , linearized = TRUE , influence = TRUE))
    total <- function(name) Reduce(`+` , lapply(parts , function(p) as.numeric(attr(p , name))))
    expect_equal(as.numeric(coef(a)) , sum(vapply(parts , coef , 0)))
    expect_equal(as.numeric(attr(a , "linearized")) , total("linearized"))
    if (x == "linearized") expect_equal(as.numeric(attr(a , "influence")) , total("influence"))
    for (p in parts) expect_equal(attr(a , "index") , attr(p , "index"))
  }
})
