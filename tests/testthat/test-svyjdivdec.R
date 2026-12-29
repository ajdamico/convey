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

# replicates may have nobody from a small group, which then adds nothing to the inequality
# between groups. the total does not depend on the groups
test_that("svyjdivdec with a group that some replicates do not have" , {
  d <- update(small_prepared()$replicates , small = ifelse(seq_along(y) == which(age < 60)[1] , "one" , as.character(rb090)))
  x <- small_data()
  x$small <- d$variables$small
  s <- subset(d , age < 60)
  rw <- weights(s , "analysis")
  one <- x$small == "one"
  expect_gt(sum(rw[one ,] == 0) , 0)
  between <- function(w) {
    w <- w * (x$age < 60)
    m <- ave(w * x$y , x$small , FUN = sum) / ave(w , x$small , FUN = sum) / (sum(w * x$y) / sum(w))
    m[w == 0] <- 1
    sum(w * (m - 1) * log(m)) / sum(w)
  }
  a <- svyjdivdec(~ y , ~ small , s , return.replicates = TRUE)
  expect_equal(coef(a)[["between"]] , between(x$rb050))
  expect_equal(as.numeric(a$replicates[, 3]) , as.numeric(apply(rw , 2 , between)))
  expect_equal(as.numeric(SE(a$mean))[1] , as.numeric(SE(svyjdiv(~ y , s))))
  expect_false(anyNA(vcov(a$mean)))
})

test_that("svyjdivdec in an empty domain" , {
  for (d in small_prepared()[c("linearized" , "replicates")]) {
    a <- svyjdivdec(~ y , ~ ag , subset(d , age > 200))
    expect_true(all(is.na(coef(a))))
    expect_true(all(is.na(SE(a))))
  }
})

test_that("svyjdivdec with missing incomes has no standard errors" , {
  # with one missing income, some replicates do not have it
  for (d in small_prepared()[c("linearized" , "replicates")]) {
    d <- update(d , y1 = replace(y , 1 , NA))
    if (has_replicates(d)) expect_gt(sum(weights(d , "analysis")[1 ,] == 0) , 1)
    for (f in list(~ ym , ~ y1)) {
      a <- svyjdivdec(f , ~ ag , d)
      expect_true(all(is.na(coef(a))))
      expect_true(all(is.na(vcov(a))))
    }
  }
})
