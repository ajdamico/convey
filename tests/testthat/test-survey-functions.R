# the functions of the survey package must give the same results with and without
# convey_prep(), in the full sample and in domains. if a new version of the survey package
# breaks this, see the notes at the top of R/survey_methods.R
skip_on_cran()

data("eusilc" , package = "laeken" , envir = environment())
names(eusilc) <- tolower(names(eusilc))
set.seed(1)
x <- eusilc[sample(nrow(eusilc) , 1000) , ]
x$poor <- as.numeric(x$eqincome < 12000)
x$income <- replace(x$eqincome , 1:20 , NA)

linearized <- svydesign(ids = ~ rb030 , strata = ~ db040 , weights = ~ rb050 , data = x)
designs <- list(
  linearized = linearized ,
  calibrated = postStratify(linearized , ~ rb090 , data.frame(rb090 = c("male" , "female") , Freq = c(4e6 , 4.2e6))) ,
  replicates = as.svrepdesign(linearized , type = "bootstrap" , replicates = 20)
)

# the same domain, selected with subset() and with `[`, and a domain of a domain
domains <- list(
  "full sample" = function(d) d ,
  "subset()" = function(d) subset(d , age > 60) ,
  "[" = function(d) d[d$variables$age > 60 , ] ,
  "subset() twice" = function(d) subset(subset(d , age > 60) , hsize > 1)
)

estimate <- function(z) c(as.vector(coef(z)) , as.vector(SE(z)))

calls <- list(
  # generic functions
  svymean = function(d) estimate(svymean(~ eqincome + age , d)) ,
  "missing values" = function(d) estimate(svymean(~ income , d , na.rm = TRUE)) ,
  "design effect" = function(d) as.vector(deff(svymean(~ eqincome , d , deff = TRUE))) ,
  svytotal = function(d) estimate(svytotal(~ rb090 , d)) ,
  svyvar = function(d) estimate(svyvar(~ eqincome , d)) ,
  svyratio = function(d) estimate(svyratio(~ income , ~ age , d , na.rm = TRUE)) ,
  svyquantile = function(d) as.vector(coef(svyquantile(~ eqincome , d , 0.5))) ,
  svyglm = function(d) {
    model <- svyglm(eqincome ~ age , d)
    c(estimate(model) , AIC(model))
  } ,
  svyranktest = function(d) as.vector(svyranktest(eqincome ~ rb090 , d)$p.value) ,
  svyby = function(d) estimate(svyby(~ eqincome , ~ rb090 , d , svyvar)) ,
  # functions that are not generic
  svyhist = function(d) {
    # svyhist always draws. this keeps the drawing out of the files
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())
    h <- svyhist(~ eqincome , d)
    c(h$breaks , h$density)
  } ,
  svyprcomp = function(d) svyprcomp(~ eqincome + age , d , scale. = TRUE)$sdev ,
  svyciprop = function(d) as.vector(attr(svyciprop(~ poor , d , method = "beta") , "ci"))
)

test_that("the results are the same with and without convey_prep()" , {
  for (design in names(designs)) {
    without <- designs[[design]]
    with <- convey_prep(without)
    for (domain in names(domains))
      for (name in names(calls))
        expect_equal(
          suppressWarnings(calls[[name]](domains[[domain]](with))) ,
          suppressWarnings(calls[[name]](domains[[domain]](without))) ,
          info = paste(name , design , domain , sep = ", ")
        )
  }
})

test_that("vectors have one value for each row of the full sample" , {
  income <- x$eqincome
  for (d in designs) {
    domain <- subset(convey_prep(d) , age > 60)
    expected <- estimate(svymean(~ eqincome , subset(d , age > 60)))
    expect_equal(estimate(svymean(income , domain)) , expected)
    expect_equal(estimate(svymean(~ income , update(domain , income = NULL))) , expected)
  }
})

test_that("domains keep all the rows, unless drop = TRUE" , {
  for (d in designs) {
    ready <- convey_prep(d)
    domain <- ready[x$age > 60 , ]
    expect_equal(nrow(domain) , nrow(x))
    expect_equal(as.vector(weights(domain , "sampling")) != 0 , x$age > 60)

    plain <- domain[, , drop = TRUE]
    expect_false(inherits(plain , "convey.design"))
    expect_equal(nrow(plain) , nrow(d[x$age > 60 , ]))
    expect_equal(estimate(svymean(~ eqincome , plain)) , estimate(svymean(~ eqincome , d[x$age > 60 , ])))
  }
})

test_that("print() and unwtd.count() give the number of rows of the domain" , {
  domain_line <- function(d) grep("^Domain:" , capture.output(print(d)) , value = TRUE)
  line <- function(rows) paste("Domain:" , sum(rows) , "of" , nrow(x) , "rows")

  for (d in designs) {
    ready <- convey_prep(d)
    old <- x$age > 60
    domain <- subset(ready , age > 60)
    expect_equal(domain_line(domain) , line(old))
    expect_equal(domain_line(ready[old , ]) , line(old))
    expect_equal(domain_line(subset(domain , rb090 == "female")) , line(old & x$rb090 == "female"))
    expect_equal(domain_line(subset(ready , age > 200)) , line(FALSE))
    # only in domains of designs prepared with convey_prep
    for (z in list(d , ready , domain[, , drop = TRUE])) expect_length(domain_line(z) , 0)

    capture.output(printed <- withVisible(print(domain)))
    expect_false(printed$visible)
    expect_identical(printed$value , domain)

    expect_equal(coef(unwtd.count(~ age , domain))[[1]] , sum(old))
    by <- svyby(~ age , ~ rb090 , domain , unwtd.count)
    expect_equal(as.vector(coef(by)) , as.vector(table(x$rb090[old])))
  }
})

test_that("relative thresholds come from the full sample in all kinds of domains" , {
  for (d in designs) {
    ready <- convey_prep(d)
    expected <- estimate(svyarpr(~ eqincome , subset(ready , age > 60)))
    expect_equal(estimate(svyarpr(~ eqincome , ready[x$age > 60 , ])) , expected)

    # the subset() of the survey package uses `[` on each imputation
    imputed <- structure(list(designs = list(ready , ready)) , class = "svyimputationList")
    imputed <- subset(imputed , age > 60)
    expect_equal(estimate(svyarpr(~ eqincome , imputed$designs[[2]])) , expected)
  }
})

test_that("the estimators of the installed survey package have a method" , {
  estimators <- survey_estimators()
  expect_true(all(c("svymean" , "svyvar" , "svyglm" , "svyquantile" , "svyby") %in% estimators))
  for (name in estimators)
    expect_false(
      is.null(getS3method(name , "convey.design" , optional = TRUE , envir = asNamespace("survey"))) ,
      info = name
    )
})
