# checks of the dimensions, before a measure is estimated

test_that("the values of k and who is poor" , {
  md <-
    multidimensional(
      list(income = 1 , school = 1 , nowater = TRUE , water = TRUE) ,
      blocks = c("money" , "education" , "housing" , "housing")
    )
  t <- summary(md)$table
  expect_equal(t$k , c(0.5 , 1 , 1.5 , 2 , 2.5 , 3))
  expect_equal(t$who , c(
    "any deprivation" , "income or school alone; nowater + water" ,
    "income + school; (income or school) + (nowater or water)" ,
    "income + school; (income or school) + nowater + water" ,
    "income + school + (nowater or water)" , "all 4 dimensions"
  ))
  expect_equal(summary(update(md , blocks = NULL))$table$who[2] , "any 2 of the 4 dimensions")
  expect_equal(summary(multidimensional(list(a = 1)))$table$who , "any deprivation")
  # too many counts
  many <- multidimensional(stats::setNames(as.list(1:15) , paste0("v" , 1:15)) , weights = sqrt(1:15))
  expect_equal(nrow(summary(many)$table) , 12)
  expect_null(summary(many)$table$who)
  expect_error(summary(md , type = "overlap") , "design")
  expect_error(plot(summary(md)) , "design")
})

# Alkire and others (2015), tables 7.2 and 7.3
test_that("overlap of Mozambique and Bangladesh" , {
  overlap <- function(p) {
    x <- data.frame(schooling = c(FALSE , FALSE , TRUE , TRUE) , attendance = c(FALSE , TRUE , FALSE , TRUE) , p = p)
    d <- convey_prep(svydesign(~ 1 , weights = ~ p , data = x))
    summary(multidimensional(list(schooling = TRUE , attendance = TRUE)) , d , type = "overlap")$table$overlap
  }
  expect_equal(round(overlap(c(47.15 , 14.52 , 22.05 , 16.27)) , 3) , 0.528)
  expect_equal(round(overlap(c(71.07 , 9.43 , 13.76 , 5.75)) , 3) , 0.379)
})

skip_on_cran()

test_that("the estimates by k are the ones of svyafc()" , {
  for (d in afc_designs()) {
    md <- afc_dimensions(weights = c(2 , 2 , 1 , 1) , k = 2)
    s <- summary(md , d)
    a <- matrix(coef(svyafc(md , d , k = s$table$k)) , ncol = 3 , byrow = TRUE)
    expect_equal(unname(as.matrix(s$table[c("H" , "A" , "M0")])) , a)
    expect_output(print(s) , "\\* +2 ")

    g <- summary(md , d , by = ~ ag)
    a <- svyby(formula(md) , ~ ag , d , svyafc , md = md , k = 3)
    expect_equal(g$table$M0[g$table$k == 3] , a$M0)
    expect_output(print(g) , "order of the groups by M0")
  }
  # 8 dimensions in 4 blocks have 22 values of k, and k = 0.5 is one of them
  x <- with_seed(5 , stats::setNames(lapply(1:8 , function(i) runif(nrow(afc_designs()$linearized)) < 0.6) , paste0("v" , 1:8)))
  e <- do.call(update , c(list(afc_designs()$linearized) , x))
  eight <- multidimensional(stats::setNames(rep(list(TRUE) , 8) , names(x)) , blocks = list(a = c("v1" , "v2") , b = c("v3" , "v4" , "v5") , c = c("v6" , "v7") , d = "v8"))
  s <- summary(eight , e)
  expect_equal(nrow(s$table) , 22)
  expect_equal(unname(as.matrix(s$table[c("H" , "A" , "M0")])) , matrix(coef(svyafc(eight , e , k = s$table$k)) , ncol = 3 , byrow = TRUE))
  expect_true(any(abs(s$table$k - 0.5) < 1e-9))

  # the values between two rows give the result of the larger one
  d <- afc_designs()$linearized
  expect_equal(coef(svyafc(md , d , k = 2.4)) , coef(svyafc(md , d , k = 3)))
})

test_that("dimensions, missing values and overlap" , {
  d <- afc_designs()$linearized
  x <- d$variables
  md <- multidimensional(list(ym = relq() , school.na = "primary" , water.na = list(deprived = "well")) , na.rm = "omit")
  t <- summary(md , d , type = "dimensions")$table
  expect_equal(t$threshold[1] , coef(svyarpt(~ ym , d , na.rm = TRUE))[[1]])
  expect_equal(t$rate[2] , coef(svymean(~ I(1 * (school.na == "none")) , d , na.rm = TRUE))[[1]])
  expect_equal(t$missing[3] , sum(x$rb050[is.na(x$water.na)]) / sum(x$rb050))

  m <- summary(md , d , type = "missing")
  expect_equal(unname(diag(m$table)) , c(150 , 80 , 60))
  expect_equal(m$table["ym" , "school.na"] , sum(is.na(x$ym) & is.na(x$school.na)))
  expect_equal(sum(m$people$people) , nrow(x))
  expect_equal(m$left$people[2] , sum(complete.cases(x[names(md)])))

  o <- summary(md , d , type = "overlap")$table
  row <- o[o$dimension1 == "school.na" & o$dimension2 == "water.na" , ]
  known <- !is.na(x$school.na) & !is.na(x$water.na)
  a <- (x$school.na == "none")[known]
  b <- (x$water.na == "well")[known]
  w <- x$rb050[known]
  expect_equal(row$overlap , sum(w[a & b]) / min(sum(w[a]) , sum(w[b])))

  for (type in c("dimensions" , "missing" , "overlap")) expect_output(print(summary(md , d , type = type)))
  expect_output(print(summary(update(md , na.rm = "keep") , d)) , "estimates are NA")

  # one person with a missing value among all is not shown as 0.0%
  one <- update(d , few = replace(nowater , 1 , NA))
  s <- summary(multidimensional(list(few = TRUE , y = 11000)) , one , type = "missing")
  expect_equal(s$people$people[2] , 1)
  expect_lt(s$people$share[2] , 0.0005)
  expect_output(print(s) , ">99.9%.*<0.1%")

  # people without any of the three dimensions: nobody has one or two missing, so the rows of
  # these numbers are not printed, but they stay in the table
  s <- summary(multidimensional(list(few = TRUE , few2 = TRUE , few3 = TRUE)) , update(one , few2 = few , few3 = few) , type = "missing")
  expect_equal(s$people$people , c(nrow(x) - 1 , 0 , 0 , 1))
  expect_output(print(s) , "\n +0 +[0-9]+ +>99.9%\n +3 +1 +<0.1%\n")
})

test_that("arguments that do not exist" , {
  d <- afc_designs()$linearized
  md <- afc_dimensions()
  expect_error(summary(md , d , k = 2) , "no k=.*update\\( md , k = \\)")
  expect_error(summary(md , k = 2) , "no k=")
  expect_error(summary(md , d , tpye = "missing") , "no tpye=")
  expect_error(summary(md , d , "k" , NULL , NA , FALSE , 2) , "no other arguments")
  # what the message says
  expect_output(print(summary(update(md , k = 2) , d)) , "\\* 2 any 2 of the 4.*the k of the object")
})

test_that("many dimensions, many groups, and the choices of na.rm" , {
  d <- afc_designs()$linearized
  x <- d$variables
  names <- paste0("v" , 1:25)
  columns <- with_seed(3 , stats::setNames(lapply(1:25 , function(i) runif(nrow(x)) < i / 50) , names))
  d <- do.call(update , c(list(d) , columns , list(g = factor(seq_len(nrow(x)) %% 9))))
  dims <- stats::setNames(rep(list(TRUE) , 25) , names)
  many <- multidimensional(dims)
  s <- summary(many , d , type = "dimensions")
  expect_equal(nrow(s$table) , 25)
  expect_output(print(s) , "and 5 more dimensions")
  expect_output(print(summary(many , d , type = "missing")) , "and 5 more dimensions")
  expect_output(print(summary(many , d , type = "overlap")) , "and 290 more pairs")
  # more than 20 values are all shown, without the combinations
  expect_equal(summary(many)$table$k , 1:25)
  expect_null(summary(many)$table$who)
  expect_no_match(capture.output(print(summary(many))) , "only some")
  # with too many values, k goes in steps
  different <- summary(multidimensional(dims[1:6] , weights = 2 ^ (0:5)) , d)
  expect_equal(different$table$k , 63 * 1:12 / 12)
  expect_null(different$table$who)
  expect_output(print(different) , "only some of the values of k")
  # the k of the object is one of them, with its own estimates and not the ones of the next
  chosen <- update(different$md , k = 7)
  s <- summary(chosen , d)
  expect_equal(s$table$k , sort(c(63 * 1:12 / 12 , 7)))
  expect_equal(unlist(s$table[s$table$k == 7 , c("H" , "A" , "M0")]) , coef(svyafc(chosen , d)) , ignore_attr = TRUE)
  expect_output(print(s) , "\\* +7 .*the k of the object, 7")
  expect_equal(summary(update(chosen , k = 63))$table$k , 63 * 1:12 / 12)

  md <- afc_dimensions(k = 1)
  expect_error(summary(md , by = ~ ag) , "with a design")
  expect_error(summary(md , d , by = "ag") , "must be a formula")
  expect_error(summary(md[1] , d , type = "overlap") , "at least two dimensions")
  missing <- multidimensional(list(school.na = "primary" , nowater = TRUE) , na.rm = "omit")
  expect_output(print(summary(missing , d)) , "80 people with a missing dimension.*left out")
  expect_output(print(summary(update(missing , na.rm = "not deprived") , d)) , "taken as not deprived")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_error(plot(summary(md , d , by = ~ g)) , "at most 8 groups")
  expect_silent(plot(update(many , blocks = as.list(stats::setNames(names , names)))))
  for (type in c("dimensions" , "missing" , "overlap")) expect_silent(plot(summary(many , d , type = type)))
  nobody <- summary(multidimensional(list(y = -1 , wealth = -1)) , d , type = "dimensions")
  expect_equal(nobody$table$rate , c(0 , 0))
  expect_silent(plot(nobody))
})

test_that("the graphs run, and leave the margins as they were" , {
  d <- afc_designs()$linearized
  md <- afc_dimensions(blocks = c("money" , "education" , "housing" , "housing") , k = 1)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  old <- graphics::par("mar")
  expect_silent(plot(md))
  expect_silent(plot(md[1:2]))
  for (type in c("k" , "dimensions" , "missing" , "overlap")) expect_silent(summary(md , d , type = type , plot = TRUE))
  expect_silent(plot(summary(md , d , by = ~ ag)))
  expect_equal(graphics::par("mar") , old)
  expect_equal(graphics::par("mfrow") , c(1 , 1))
})
