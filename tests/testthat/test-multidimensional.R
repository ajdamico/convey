# the object with the dimensions, and its check against the design

blocks <- c(income = "money" , school = "education" , nowater = "housing" , water = "housing")
example_object <- function(...)
  multidimensional(
    list(income = relq(percent = 0.6 , quantiles = 0.5) , school = "primary" , nowater = TRUE , water = list(deprived = c("well" , "river"))) , ...
  )

test_that("weights, by dimension and by block" , {
  w <- function(...) unname(weights(example_object(...)))
  expect_equal(w() , rep(1 , 4))
  expect_equal(w(weights = c(2 , 2 , 1 , 1)) , c(2 , 2 , 1 , 1))
  expect_equal(w(weights = c(water = 4 , nowater = 3 , school = 2 , income = 1)) , 1:4)
  expect_equal(w(blocks = blocks) , c(1 , 1 , 0.5 , 0.5))
  expect_equal(w(blocks = unname(blocks)) , c(1 , 1 , 0.5 , 0.5))
  by.block <- c(housing = 1 , money = 2 , education = 1)
  expect_equal(w(blocks = rev(blocks) , weights = by.block) , c(2 , 1 , 0.5 , 0.5))
  md <- example_object(blocks = blocks , weights = c(income = 2 , school = 1 , nowater = 0.8 , water = 0.2))
  expect_equal(weights(md , by = "block") , c(money = 2 , education = 1 , housing = 1))

  expect_error(w(weights = c(1 , 0 , 1 , 1)) , "positive")
  expect_error(w(weights = 1:3) , "4 dimensions")
  expect_error(w(blocks = blocks , weights = 1:3) , "use their names")
  expect_error(w(blocks = blocks , weights = c(money = 1 , school = 1 , housing = 1)) , "not both")
  expect_error(w(blocks = blocks , weights = c(money = 1 , housing = 1)) , "education")
  expect_error(w(weights = c(income = 1 , school = 1 , nowater = 1 , watr = 1)) , "watr")
  expect_error(w(blocks = blocks[-1]) , "income")
  expect_error(weights(example_object() , by = "block") , "no blocks")
})

test_that("all the problems of the thresholds are in one error" , {
  error <- tryCatch(
    multidimensional(list(a = c(1 , 2) , b = c("x" , "y") , c = list(percent = 0.5) , d = 1 , e = list(deprived = character(0)))) ,
    error = conditionMessage
  )
  for (v in c("`a`" , "`b`" , "`c`" , "`e`")) expect_match(error , v , fixed = TRUE)
  expect_false(grepl("`d`" , error , fixed = TRUE))

  expect_error(multidimensional(list(1 , 2)) , "name")
  expect_error(multidimensional(list(a = 1 , a = 2)) , "repeated")
  expect_error(multidimensional(list(k = 1)) , "arguments")
  expect_error(multidimensional(c(a = 1)) , "named list")
  expect_error(multidimensional(list(a = Inf)) , "finite")
  expect_error(multidimensional(list(a = NULL)) , "`a`")
  expect_error(multidimensional(list(a = ~ x + z)) , "one variable")
  expect_error(multidimensional(list(a = list(abs_thresh = 1 , percent = 0.5))) , "only for")
  expect_error(multidimensional(list(a = relq(quantiles = 50))) , "between 0 and 1")
  expect_error(multidimensional(list(a = relq(quantile = 0.5))) , "unknown")
  expect_error(multidimensional(list(a = relq(strict = NA))) , "strict")
})

test_that("blocks as a list" , {
  a <- example_object(blocks = c(income = "money" , school = "education" , nowater = "housing" , water = "housing") , k = 1)
  by.block <- list(housing = c("water" , "nowater") , money = "income" , education = "school")
  # the order of the list does not matter
  expect_identical(example_object(blocks = by.block , k = 1) , a)
  expect_identical(update(example_object(k = 1) , blocks = by.block) , a)
  expect_equal(weights(example_object(blocks = by.block , weights = c(money = 2 , education = 1 , housing = 1))) ,
    c(income = 2 , school = 1 , nowater = 0.5 , water = 0.5))
  # a block can have the name of its dimension
  expect_equal(weights(example_object(blocks = list(income = "income" , other = c("school" , "nowater" , "water"))) , by = "block") , c(income = 1 , other = 1))

  expect_error(example_object(blocks = by.block[-1]) , "not in any block: `nowater`, `water`\\.")
  expect_error(example_object(blocks = blocks[-1]) , "not in any block: `income`")
  expect_error(example_object(blocks = c(by.block , list(more = "income"))) , "more than once: `income`")
  expect_error(example_object(blocks = c(by.block , list(more = "wages"))) , "not dimensions: `wages`")
  # a wrong name gives both problems
  expect_error(example_object(blocks = list(money = "wages" , education = "school" , housing = c("nowater" , "water"))) , "any block: `income`.*not dimensions: `wages`")
  expect_error(example_object(blocks = c(by.block , list(money = "income"))) , "blocks are repeated: `money`")
  expect_error(example_object(blocks = c(by.block , list(more = character(0)))) , "one or more dimensions")
  expect_error(example_object(blocks = unname(by.block)) , "name of a block")
  expect_error(example_object(blocks = unlist(by.block)) , "use a list in blocks=")
})

test_that("thresholds with options that do not go together" , {
  wrong <- function(...) multidimensional(list(a = list(...)))
  expect_error(wrong(deprived = "x" , strict = FALSE) , "cannot have other elements")
  expect_error(wrong(type_thresh = "abs") , "`abs_thresh` is needed")
  expect_error(wrong(type_thresh = "relm" , abs_thresh = 1) , '`abs_thresh` is only for')
  expect_error(wrong(type_thresh = "relm" , quantiles = 0.5) , '`quantiles` is only for')
  expect_error(wrong(type_thresh = "relq" , percent = -1) , "positive number")
  expect_error(example_object(blocks = c("a" , "b")) , "one block for each dimension")
  expect_error(example_object(blocks = c("a" , "b" , "" , "b")) , "missing or empty")
  expect_error(example_object(k = "a") , "one number")
  expect_error(update(example_object() , 2) , "must have names")
  expect_identical(example_object()[] , example_object())
})

test_that("k and na.rm" , {
  expect_error(example_object(k = 5) , "k = 5 is above 4.*a number between 0 and 4")
  expect_error(example_object(k = -1) , "between")
  expect_error(example_object(k = 1:2) , "one number")
  expect_error(example_object(na.rm = "drop") , "not deprived")
  # three times 1/3 is not exactly 1
  expect_silent(multidimensional(list(a = 1 , b = 1 , c = 1) , weights = rep(0.1 , 3) , k = 0.1 + 0.2))
  expect_equal(attr(example_object(na.rm = TRUE) , "na.rm") , "omit")
  expect_equal(attr(example_object(na.rm = FALSE) , "na.rm") , "keep")
})

test_that("shares that are not zero or one are not shown as 0% or 100%" , {
  expect_equal(share(c(0 , 0.0003 , 0.0005001 , 0.125 , 0.9994 , 0.9997 , 1) , 1) , c("0.0%" , "<0.1%" , "0.1%" , "12.5%" , "99.9%" , ">99.9%" , "100.0%"))
  expect_equal(share(c(0 , 0.003 , 0.33 , 0.997 , 1)) , c("0%" , "<1%" , "33%" , ">99%" , "100%"))
  # rounding errors of sums
  expect_equal(share(c(1e-17 , 1 - 1e-15 , 1 + 1e-15) , 1) , c("0.0%" , "100.0%" , "100.0%"))
  expect_equal(share(c(NA , NaN , 0.5) , 1) , c("NA" , "NA" , "50.0%"))
  expect_equal(share(numeric(0)) , character(0))
})

test_that("print() and as.data.frame()" , {
  md <- example_object(blocks = blocks , k = 1)
  expect_output(print(md) , "4 dimensions in 3 blocks")
  expect_output(print(md) , "income +< 60% of the median +relative +1.0 +33.3%")
  expect_output(print(md) , 'school +below "primary" +ordered')
  expect_output(print(md) , "housing +1.0 +33.3%\n +nowater +TRUE +logical +0.5 +16.7%")
  expect_output(print(md) , "total +3.0 +100.0%")
  expect_output(print(md) , "poor: at least 1 of 3, 33% of the total weight")
  expect_output(print(example_object(k = 2)) , "poor: at least 2 of 4")
  expect_output(print(example_object(k = 0)) , "at least one dimension")
  expect_output(print(example_object()) , "k is not set\nk goes from 0 to 4, the total of the weights")
  expect_output(print(md) , "k goes from 0 to 3, the total")
  expect_output(print(example_object(weights = rep(0.25 , 4))) , "k goes from 0 to 1, the total")
  expect_output(print(update(md , income = relq(strict = FALSE))) , "<= 60%")
  expect_output(print(update(md , income = ~ z)) , "< z")
  expect_output(print(update(md , income = relq(quantiles = 0.25))) , "quantile 0.25")
  expect_output(print(example_object(na.rm = "omit")) , "are left out")
  expect_output(print(example_object(na.rm = "not deprived")) , "counts as no deprivation")
  expect_output(print(multidimensional(list(a = 1) , blocks = list(one = "a"))) , "1 dimension in 1 block\n")
  many <- multidimensional(stats::setNames(as.list(1:51) , paste0("v" , 1:51)))
  expect_output(print(many) , "and 31 more dimensions")
  expect_false(any(grepl("more dimensions" , capture.output(print(many , n = 51)))))

  tab <- as.data.frame(md)
  expect_named(tab , c("dimension" , "block" , "deprived" , "type" , "weight" , "share"))
  expect_equal(sum(tab$share) , 1)
  expect_null(as.data.frame(example_object())$block)
})

test_that("update(), [, names(), length() and formula()" , {
  md <- example_object(blocks = blocks , weights = c(money = 2 , education = 1 , housing = 1) , k = 2)
  expect_identical(names(md) , names(blocks))
  expect_length(md , 4)
  expect_equal(deparse(formula(md)) , "~income + school + nowater + water")
  expect_identical(update(md) , md)
  # every type of threshold survives a change of another part
  expect_equal(as.data.frame(update(md , k = 1)) , as.data.frame(md))
  other <- multidimensional(list(a = ~ z , b = NA , c = list(type_thresh = "relm" , percent = 0.5) , d = list(abs_thresh = 3 , strict = FALSE)))
  expect_equal(as.data.frame(update(other , k = 1)) , as.data.frame(other))

  expect_match(as.data.frame(update(md , income = 500))$deprived[1] , "< 500")
  expect_equal(unname(weights(update(md , blocks = NULL , weights = NULL))) , rep(1 , 4))
  expect_true(is.na(attr(update(md , k = NA) , "k")))
  expect_error(update(md , incme = 1) , "incme")
  expect_error(update(md , income = NULL) , "drop")
  expect_error(update(md , weights = c(money = 1 , education = 0.2 , housing = 0.2)) , "total")

  expect_equal(weights(md[-1]) , weights(md)[-1])
  expect_equal(weights(md[c("school" , "income")]) , weights(md)[c("school" , "income")])
  expect_error(md["housing"] , "housing")
  expect_error(md["water"] , "update")
  expect_error(md[7] , "at least one")
})

skip_on_cran()

test_that("the check with the design lists all the problems" , {
  d <- afc_designs()$linearized
  check <- function(...) check_multidimensional(multidimensional(list(...)) , d)
  error <- tryCatch(check(school = "primry" , water = "well" , ghost = 1 , y = 10 , nowater = 1) , error = conditionMessage)
  expect_match(error , 'level "primry" does not exist')
  expect_match(error , "`water`: the variable is not ordered, so its threshold must be list( deprived = )" , fixed = TRUE)
  expect_match(error , "`ghost`: is not in the design" , fixed = TRUE)
  expect_match(error , "`nowater`: the variable is logical, so its threshold must be TRUE or FALSE" , fixed = TRUE)
  expect_false(grepl("`y`" , error , fixed = TRUE))

  expect_error(check(school = "none") , "lowest")
  expect_error(check(water = list(deprived = c("well" , "lake"))) , '"lake"')
  expect_error(check(y = TRUE) , "0 and 1")
  expect_error(check(y = NA) , "no threshold")
  expect_error(check(y = ~ ghost) , "ghost")
  expect_error(check(y = ~ water) , "not numeric")
  expect_error(check(y = "none") , "the variable is numeric, so its threshold must be a number")
  expect_error(check(school = 1) , "ordered factor, so its threshold must be the name of a level")
  expect_error(svyafc(multidimensional(list(y = 1) , k = 1) , small_design()) , "convey_prep")
  expect_error(svyafc(multidimensional(list(y = 1) , k = 1) , small_design()) , "multidimensional measures")
})

test_that("integers give a warning, except with TRUE or FALSE" , {
  d <- update(afc_designs()$linearized , int = as.integer(age) , bin = as.integer(nowater))
  expect_warning(a <- svyafc(multidimensional(list(int = 30) , k = 1) , d) , "`int` is an integer" , fixed = TRUE)
  expect_equal(numbers(a) , numbers(svyafc(multidimensional(list(age = 30) , k = 1) , d)))
  expect_silent(svyafc(multidimensional(list(bin = TRUE) , k = 1) , d))
})

test_that("only the values of the domain are checked, unless the threshold is relative" , {
  d <- afc_designs()$linearized
  d <- update(d , odd = ifelse(ag == "old" , 7 , binary) , y.na = ifelse(ag == "old" , NA , y) , negative = ifelse(ag == "old" , -1 , y))
  s <- subset(d , ag == "young")
  expect_equal(
    numbers(svyafc(multidimensional(list(odd = FALSE , y.na = 9000) , k = 1) , s)) ,
    numbers(svyafc(multidimensional(list(binary = FALSE , y = 9000) , k = 1) , s))
  )
  expect_error(svyafc(multidimensional(list(odd = FALSE) , k = 1) , d) , "0 and 1")
  expect_equal(numbers(svyafc(multidimensional(list(negative = 9000) , k = 1) , s , g = 1)) , numbers(svyafc(multidimensional(list(y = 9000) , k = 1) , s , g = 1)))
  expect_error(svyafc(multidimensional(list(negative = 9000) , k = 1) , d , g = 1) , "negative")
  expect_true(all(is.na(coef(quietly(svyafc(multidimensional(list(y.na = relq()) , k = 1) , s))))))
  expect_error(quietly(svyafc(multidimensional(list(negative = relq(quantiles = 0.1)) , k = 1) , d)) , "must be positive")
})

test_that("nobody or everybody deprived in a dimension gives a warning, about the full sample" , {
  d <- afc_designs()$linearized
  expect_warning(svyafc(multidimensional(list(y = 0.5 , nowater = TRUE) , k = 1) , d) , "nobody is deprived in `y`")
  expect_warning(svyafc(multidimensional(list(y = 1e9 , nowater = TRUE) , k = 1) , d) , "everybody is deprived in `y`")
  d <- update(d , group = ifelse(y < 9000 , "poor" , "rich"))
  expect_silent(svyafc(multidimensional(list(y = 9000 , nowater = TRUE) , k = 1) , subset(d , group == "rich")))
})

test_that("variables of other types" , {
  d <- afc_designs()$linearized
  labelled <- function(x , class) structure(as.numeric(x) , class = class , labels = c(no = 0 , yes = 1))
  d <- update(
    d , text = as.character(water) , haven = labelled(nowater , c("haven_labelled" , "vctrs_vctr" , "double")) ,
    hmisc = labelled(nowater , "labelled") , date = as.Date("2020-01-01") + seq_along(y) , complex = complex(real = y)
  )
  f <- function(...) svyafc(multidimensional(list(...) , k = 0) , d)
  # text and ordered factors give the same as a factor
  a <- f(water = list(deprived = c("well" , "river")))
  expect_equal(numbers(f(text = list(deprived = c("well" , "river")))) , numbers(a))
  for (category in c("well" , "river" , "pipe")) {
    share <- coef(svymean(~ one , update(d , one = 1 * (text == category))))[[1]]
    expect_equal(coef(f(text = list(deprived = category)))[["H"]] , share)
    expect_equal(coef(f(water = list(deprived = category)))[["H"]] , share)
  }
  expect_equal(numbers(f(school = list(deprived = "none"))) , numbers(f(school = "primary")))
  expect_error(f(haven = TRUE) , "`haven`: is a 'labelled' variable")
  expect_error(f(hmisc = 1) , "`hmisc`: is a 'labelled' variable")
  expect_error(f(text = list(deprived = "lake")) , "category \"lake\" does not exist")
  expect_error(f(water = list(deprived = c("lake" , "well" , "sea"))) , "categories \"lake\", \"sea\" do not exist")
  expect_error(f(text = "well") , "not ordered")
  expect_error(f(text = 1) , "the variable is text, so its threshold must be list")
  expect_error(f(nowater = 1) , "the variable is logical, so its threshold must be TRUE or FALSE")
  expect_error(f(nowater = list(deprived = "a")) , "the variable is logical, so its threshold must be TRUE or FALSE")
  expect_error(f(water = TRUE) , "the variable is a factor, so its threshold must be list")
  expect_error(f(school = 1) , "the variable is an ordered factor, so its threshold must be the name of a level")
  expect_error(f(date = 18300) , "`date`: the variable is of a type that is not supported. convert it first")
  expect_error(f(complex = 1) , "of a type that is not supported")
  # all the problems in one message
  expect_error(f(water = 1 , nowater = 1) , "`water`.*`nowater`")
})
