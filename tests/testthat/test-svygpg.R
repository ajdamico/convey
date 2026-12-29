skip_on_cran()

check_measure(
  svygpg ,
  args = list(sex = ~ sex) ,
  formula = ~ earningshour ,
  by = "location" ,
  domain = "AT1" ,
  data = "ses" ,
  linearized = FALSE ,
  deff = FALSE ,
  tolerance = list(cv = 0.05 , cv.by = 0.1 , cv.domain = 0.05)
)

test_that("svygpg works on unweighted designs" , expect_unweighted(svygpg , sex = ~ sex))

test_that("svygpg does not depend on the levels of sex" , {
  sex <- as.character(small_data()$rb090)
  other <- ifelse(small_data()$age < 18 , "child" , sex)
  for (design in small_prepared()[c("linearized" , "poststratified" , "replicates")]) {
    design <-
      update(
        design ,
        reversed = factor(sex , levels = c("female" , "male")) ,
        text = sex ,
        unused = factor(sex , levels = c("male" , "other" , "female")) ,
        renamed = factor(sex , labels = c("F" , "M")) ,
        third = factor(other)
      )
    a <- svygpg(~ y , design , sex = ~ rb090)
    for (v in c("reversed" , "text" , "unused"))
      expect_same_estimates(svygpg(~ y , design , sex = stats::reformulate(v)) , a)

    # the gap and its variance from the two means
    means <- svyby(~ y , ~ rb090 , design , svymean , covmat = TRUE)
    m <- coef(means)
    expect_equal(as.numeric(coef(a)) , as.numeric(1 - m["female"] / m["male"]))
    if (!has_replicates(design))
      expect_equal(as.numeric(SE(a)) , as.numeric(SE(svycontrast(means , quote(1 - female / male)))))

    expect_error(svygpg(~ y , design , sex = ~ renamed) , "'male' and 'female'")
    expect_error(svygpg(~ y , design , sex = ~ third) , "'male' and 'female'")
    # another label outside the domain is no problem
    adults <- subset(design , age >= 18)
    expect_same_estimates(svygpg(~ y , adults , sex = ~ third) , svygpg(~ y , adults , sex = ~ rb090))
    expect_true(is.na(coef(svygpg(~ y , subset(design , rb090 == "male") , sex = ~ rb090))))
  }
})

test_that("svygpg matches vardpoor" , {
  skip_if_not_installed("vardpoor")
  x <- eusilc_data()
  x$gender <- ifelse(x$rb090 == "male" , 1 , 2)
  design <- convey_prep(svydesign(~ db030 , strata = ~ db040 , weights = ~ rb050 , data = x , nest = TRUE))
  a <- svygpg(~ eqincome , design , sex = ~ rb090)
  v <- vardpoor::lingpg(Y = "eqincome" , gender = "gender" , id = "rb030" , weight = "rb050" , dataset = x)
  lin <- as.data.frame(v$lin)
  design <- update(design , lin = lin[match(x$rb030 , lin[[1]]) , 2])
  expect_equal(100 * as.numeric(coef(a)) , v$value[[ncol(v$value)]])
  expect_equal(100 * as.numeric(SE(a)) , as.numeric(SE(svytotal(~ lin , design))))
})

test_that("each variable of svygpg leaves out only its own replicates" , {
  x <- with_seed(3 , data.frame(y1 = rlnorm(12 , 9 , 0.4) , y2 = rlnorm(12 , 9 , 0.4) , w = 10))
  x$sex <- rep(c("male" , "female") , c(3 , 9))
  # only one man has the second income, so many replicates do not have any
  x$y2[1:2] <- NA
  d <- convey_prep(with_seed(3 , as.svrepdesign(svydesign(~ 1 , weights = ~ w , data = x) , type = "bootstrap" , replicates = 100)))
  gap <- function(f , ...) without_warning(svygpg(f , d , sex = ~ sex , na.rm = TRUE , ...) , "discarded")
  both <- gap(~ y1 + y2 , return.replicates = TRUE)
  missing <- colSums(is.na(both$replicates))
  expect_gt(missing[["y2"]] , missing[["y1"]])
  expect_equal(as.numeric(SE(both)) , as.numeric(c(SE(gap(~ y1)) , SE(gap(~ y2)))))
  # the covariance uses the replicates that both have
  used <- stats::complete.cases(both$replicates)
  hand <- svrVar(both$replicates[used , ] , d$scale , d$rscales[used] , mse = d$mse , coef = coef(both))
  expect_equal(vcov(both)[1 , 2] , hand[1 , 2])
  expect_warning(svygpg(~ y1 , d , sex = ~ sex) , "discarded")
})
