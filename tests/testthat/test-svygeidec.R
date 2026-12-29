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

test_that("svygeidec with values of epsilon close to 0 and to 1" , {
  for (d in small_prepared()[c("linearized" , "replicates")]) for (limit in 0:1) {
    dec <- function(epsilon) svygeidec(~ y , ~ db040 , d , epsilon = epsilon , linearized = TRUE)
    exact <- dec(limit)
    for (change in c(5.6e-17 , -1e-9 , -1e-14 , 1e-14 , 1e-9)) {
      a <- dec(limit + change)
      info <- paste(limit , change)
      for (i in 1:3) expect_equal(coef(a)[[i]] , coef(exact)[[i]] , tolerance = 1e-6 , info = info)
      expect_equal(as.numeric(SE(a)) , as.numeric(SE(exact)) , tolerance = 1e-6 , info = info)
      expect_same_scale(attr(a , "linearized") , attr(exact , "linearized") , 1e-6 , info = info)
    }
  }
})

# replicates may have nobody from a small group, which then adds nothing to the inequality
# between groups. the total does not depend on the groups
test_that("svygeidec with a group that some replicates do not have" , {
  d <- update(small_prepared()$replicates , small = ifelse(seq_along(y) == which(age < 60)[1] , "one" , as.character(rb090)))
  x <- small_data()
  x$small <- d$variables$small
  s <- subset(d , age < 60)
  rw <- weights(s , "analysis")
  one <- x$small == "one"
  expect_gt(sum(rw[one ,] == 0) , 0)
  for (epsilon in c(-1 , 0 , 0.5 , 1 , 2)) {
    # between groups: the index with the mean of the group of each person
    between <- function(w) {
      w <- w * (x$age < 60)
      mean <- sum(w * x$y) / sum(w)
      m <- ave(w * x$y , x$small , FUN = sum) / ave(w , x$small , FUN = sum) / mean
      m[w == 0] <- 1
      z <- if (epsilon == 0) -log(m) else if (epsilon == 1) m * log(m) else (m ^ epsilon - 1) / (epsilon * (epsilon - 1))
      sum(w * z) / sum(w)
    }
    a <- svygeidec(~ y , ~ small , s , epsilon = epsilon , return.replicates = TRUE)
    expect_equal(coef(a)[["between"]] , between(x$rb050) , info = paste("epsilon" , epsilon))
    expect_equal(as.numeric(a$replicates[, 3]) , as.numeric(apply(rw , 2 , between)) , info = paste("epsilon" , epsilon))
    total <- svygei(~ y , s , epsilon = epsilon)
    expect_equal(as.numeric(SE(a$mean))[1] , as.numeric(SE(total)) , info = paste("epsilon" , epsilon))
    expect_false(anyNA(vcov(a$mean)))
  }
})

test_that("svygeidec in an empty domain" , {
  for (d in small_prepared()[c("linearized" , "replicates")]) {
    a <- svygeidec(~ y , ~ ag , subset(d , age > 200))
    expect_true(all(is.na(coef(a))))
    expect_true(all(is.na(SE(a))))
  }
})

test_that("the components of svygeidec are the ones of shorrocks (1984), by hand" , {
  x <- small_data()
  x <- x[x$age < 60 ,]
  index <- function(y , w , epsilon) {
    r <- y / (sum(w * y) / sum(w))
    z <- if (epsilon == 0) -log(r) else if (epsilon == 1) r * log(r) else (r ^ epsilon - 1) / (epsilon * (epsilon - 1))
    sum(w * z) / sum(w)
  }
  groups <- split(x , x$db040)
  share <- function(f) vapply(groups , f , 0) / f(x)
  p <- share(function(z) sum(z$rb050))
  s <- share(function(z) sum(z$rb050 * z$y))
  for (epsilon in c(-1 , 0 , 0.5 , 1 , 2)) {
    each <- vapply(groups , function(z) index(z$y , z$rb050 , epsilon) , 0)
    within <- sum(s ^ epsilon * p ^ (1 - epsilon) * each)
    between <- index(s / p , p , epsilon)
    for (d in small_prepared()[c("linearized" , "replicates")]) {
      a <- svygeidec(~ y , ~ db040 , subset(d , age < 60) , epsilon = epsilon)
      expect_equal(as.numeric(coef(a)) , c(index(x$y , x$rb050 , epsilon) , within , between) , info = paste("epsilon" , epsilon))
    }
  }
})

test_that("groups that are crossed, in the decompositions by group" , {
  x <- small_data()
  # some people without one of the groups
  x$agm <- replace(x$ag , 1:20 , NA)
  for (d in lapply(list(small_design(x) , small_replicates(small_design(x))) , convey_prep)) for (z in list(d , subset(d , age < 60))) {
    for (f in list(svygeidec , svyjdivdec)) {
      a <- f(~ y , ~ ag:rb090 , z)
      expect_same_estimates(a , f(~ y , ~ interaction(ag , rb090) , z))
      expect_false(isTRUE(all.equal(coef(a) , coef(f(~ y , ~ ag , z)))))
      expect_same_estimates(f(~ y , ~ agm:rb090 , z , na.rm = TRUE) , f(~ y , ~ interaction(agm , rb090) , z , na.rm = TRUE))
      expect_identical(unname(is.na(coef(f(~ y , ~ agm:rb090 , z)))) , c(FALSE , TRUE , TRUE))
    }
  }
})
