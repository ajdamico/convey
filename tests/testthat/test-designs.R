# designs of real surveys: calibrated weights, strata with one cluster, and databases
# with variables created by update()

skip_on_cran()

# measures that are means, with the variables that they are means of
with_means <- function(d)
  update(d ,
    poor = 1 * (2 * (y < 10000) + (school < "secondary") + nowater + (water != "pipe") >= 2) ,
    rate = 1 * (y <= 11000) ,
    gap = pmax(1 - y / 11000 , 0) ,
    loggap = ifelse(y <= 11000 , log(11000 / y) , 0) ,
    old = 1 * (ag == "old")
  )
md <- multidimensional(
  list(y = 10000 , school = "secondary" , nowater = TRUE , water = list(deprived = c("well" , "river"))) ,
  weights = c(2 , 1 , 1 , 1) , k = 2
)
measures <- list(
  poor = function(d) svyafc(md , d) ,
  rate = function(d) svyfgt(~ y , d , g = 0 , abs_thresh = 11000) ,
  gap = function(d) svyfgt(~ y , d , g = 1 , abs_thresh = 11000) ,
  loggap = function(d) svywatts(~ y , d , abs_thresh = 11000)
)

expect_means <- function(d , info) {
  old <- subset(d , ag == "old")
  for (v in names(measures)) {
    a <- measures[[v]](d)
    b <- svymean(stats::reformulate(v) , d)
    expect_equal(c(coef(a)[[1]] , SE(a)[[1]]) , c(coef(b)[[1]] , SE(b)[[1]]) , info = paste(info , v))
    # a mean in a domain is a ratio in the full sample, where all the rows and strata are kept
    a <- measures[[v]](old)
    b <- svyratio(stats::as.formula(paste("~ I(old *" , v , ")")) , ~ old , d)
    expect_equal(c(coef(a)[[1]] , SE(a)[[1]]) , c(coef(b)[[1]] , SE(b)[[1]]) , info = paste(info , "domain" , v))
  }
  # the variance is the one of the total of the linearized variable
  for (estimator in c("osier" , "eurostat")) {
    a <- svygini(~ y , d , estimator = estimator , linearized = TRUE)
    b <- svytotal(as.numeric(attr(a , "linearized")) , d)
    expect_equal(SE(a)[[1]] , SE(b)[[1]] , info = paste(info , "gini" , estimator))
  }
  a <- svyafcdec(md , d , type = "censored")
  expect_equal(sum(coef(a) * c(2 , 1 , 1 , 1)) / 5 , coef(svyafc(md , d))[["M0"]] , info = paste(info , "censored"))
}

test_that("calibrated weights" , {
  d <- small_design(afc_data())
  income <- 6.8e5 * 21000
  sex <- data.frame(rb090 = c("male" , "female") , Freq = c(3.2e5 , 3.6e5))
  age <- data.frame(ag = c("young" , "old") , Freq = c(3e5 , 3.8e5))
  calibrated <- list(
    calibrate = calibrate(d , ~ rb090 + y , c(6.8e5 , 3.6e5 , income)) ,
    rake = rake(d , list(~ rb090 , ~ ag) , list(sex , age))
  )
  for (n in names(calibrated)) expect_means(with_means(convey_prep(calibrated[[n]])) , n)
  # the total of the income is known, so it has no variance
  total <- svytotal(~ y , convey_prep(calibrated$calibrate))
  expect_equal(c(coef(total)[[1]] / income , SE(total)[[1]] / income) , c(1 , 0))
})

test_that("strata with only one cluster" , {
  x <- afc_data()
  # one person in one of the strata
  x <- x[x$db040 != "Burgenland" | x$rb030 == x$rb030[x$db040 == "Burgenland"][1] ,]
  expect_equal(sum(x$db040 == "Burgenland") , 1)
  d <- with_means(convey_prep(small_design(x)))
  old <- options(survey.lonely.psu = "fail" , survey.adjust.domain.lonely = FALSE)
  on.exit(options(old))
  for (name in names(measures)) expect_error(measures[[name]](d) , "only one PSU" , info = name)
  se <- numeric()
  for (lonely in c("adjust" , "average" , "remove" , "certainty")) for (domain in c(FALSE , TRUE)) {
    options(survey.lonely.psu = lonely , survey.adjust.domain.lonely = domain)
    expect_means(d , paste(lonely , domain))
    se[lonely] <- SE(measures$gap(d))[[1]]
  }
  # the options do change the standard errors
  expect_equal(se[["remove"]] , se[["certainty"]])
  expect_equal(length(unique(signif(se , 8))) , 3)
})

test_that("variables created by update() in databases" , {
  skip_if_not_installed("RSQLite")
  x <- small_data()
  text <- x[c("rb030" , "db040" , "rb050" , "y" , "age" , "rb090" , "ag")]
  for (v in c("db040" , "rb090" , "ag")) text[[v]] <- as.character(text[[v]])
  file <- tempfile(fileext = ".db")
  con <- DBI::dbConnect(RSQLite::SQLite() , file)
  DBI::dbWriteTable(con , "small" , text)
  DBI::dbDisconnect(con)
  database <- svydesign(~ rb030 , strata = ~ db040 , weights = ~ rb050 , data = "small" , dbname = file , dbtype = "SQLite")
  on.exit({
    close(database)
    unlink(file)
  })
  # a new variable that uses another one, and one that replaces a column of the table
  change <- function(d) update(update(d , y2 = y * 1.5 + 100) , y3 = y2 * 2 , ag = ifelse(age >= 50 , "old" , "young"))
  cases <- list(
    before = function(d) convey_prep(change(d)) ,
    after = function(d) change(convey_prep(d)) ,
    domain = function(d) change(subset(convey_prep(d) , age > 20)) ,
    selection = function(d) subset(convey_prep(change(d)) , y2 > 10000)
  )
  m <- c(one_number() , decompositions())
  for (k in names(cases)) {
    a <- cases[[k]](database)
    b <- cases[[k]](small_design(x))
    for (name in setdiff(names(m) , if (k == "selection") c("fgtdec.abs" , "wattsdec.abs")))
      expect_same_estimates(m[[name]](~ y3 , a) , m[[name]](~ y3 , b) , info = paste(k , name))
    for (estimator in c("osier" , "eurostat")) {
      by.a <- svyby(~ y3 , ~ ag , a , svygini , estimator = estimator , covmat = TRUE)
      by.b <- svyby(~ y3 , ~ ag , b , svygini , estimator = estimator , covmat = TRUE)
      expect_equal(as.numeric(coef(by.a)) , as.numeric(coef(by.b)) , info = paste(k , estimator))
      expect_same_scale(unname(vcov(by.a)) , unname(vcov(by.b)) , info = paste(k , estimator))
    }
  }
})
