# the covariances between the domains of svyby( ... , covmat = TRUE ), for each function, in
# linearized and in replicate-weighted designs
skip_on_cran()

library(survey)

data("eusilc" , package = "laeken" , envir = environment())
names(eusilc) <- tolower(names(eusilc))
eusilc$sex <- factor(tolower(as.character(eusilc$rb090)) , levels = c("male" , "female"))
eusilc$agegroup <- factor(eusilc$age >= 40 , labels = c("under 40" , "40 or more"))

# households are the clusters, and most have people of both sexes and age groups. so the
# estimates of these domains are correlated
set.seed(1)
households <- unique(eusilc[, c("db030" , "db040")])
households <- households[sample(nrow(households) , 2000) , "db030"]
x <- eusilc[eusilc$db030 %in% households ,]

des <- svydesign(ids = ~ db030 , strata = ~ db040 , weights = ~ rb050 , data = x)
des_rep <- as.svrepdesign(des , type = "bootstrap" , replicates = 200)
designs <- list(linearized = convey_prep(des) , replicates = convey_prep(des_rep))

# by: the domains. strata: whether the measure of a stratum only depends on its own sample, so
# that the covariances between strata are zero. a relative threshold comes from all strata
measure <- function(FUN , ... , by = ~ sex , strata = TRUE)
  list(FUN = FUN , args = list(...) , by = by , strata = strata)

measures <-
  list(
    svyarpt = measure(svyarpt) ,
    svyarpr = measure(svyarpr , strata = FALSE) ,
    svyrmir = measure(svyrmir , age = ~ age , agelim = 65) ,
    svyrmpg = measure(svyrmpg , strata = FALSE) ,
    svypoormed = measure(svypoormed , strata = FALSE) ,
    svyfgt_abs = measure(svyfgt , g = 1 , abs_thresh = 12000) ,
    svyfgt_relq = measure(svyfgt , g = 1 , type_thresh = "relq" , strata = FALSE) ,
    svyfgt_relm = measure(svyfgt , g = 1 , type_thresh = "relm" , strata = FALSE) ,
    svyfgtdec_abs = measure(svyfgtdec , g = 2 , abs_thresh = 12000) ,
    svyfgtdec_relq = measure(svyfgtdec , g = 2 , type_thresh = "relq" , strata = FALSE) ,
    svywatts_abs = measure(svywatts , abs_thresh = 12000) ,
    svywatts_relq = measure(svywatts , type_thresh = "relq" , strata = FALSE) ,
    svywattsdec_abs = measure(svywattsdec , abs_thresh = 12000) ,
    svywattsdec_relq = measure(svywattsdec , type_thresh = "relq" , strata = FALSE) ,
    svyrich_abs = measure(svyrich , type_measure = "Cha" , g = 1 , abs_thresh = 25000) ,
    svyrich_relq = measure(
      svyrich ,
      type_measure = "Cha" ,
      g = 1 ,
      type_thresh = "relq" ,
      percent = 1.5 ,
      strata = FALSE
    ) ,
    svygpg = measure(svygpg , sex = ~ sex , by = ~ agegroup) ,
    svyqsr = measure(svyqsr) ,
    svyiqalpha = measure(svyiqalpha , alpha = 0.5) ,
    svyisq = measure(svyisq , alpha = 0.5) ,
    svylorenz = measure(svylorenz , quantiles = c(0.25 , 0.5) , plot = FALSE) ,
    svygini = measure(svygini) ,
    svygini_eurostat = measure(svygini , estimator = "eurostat") ,
    svyzenga = measure(svyzenga) ,
    svyzenga_langel = measure(svyzenga , estimator = "langel") ,
    svyatk = measure(svyatk , epsilon = 1) ,
    svygei = measure(svygei , epsilon = 1) ,
    svygeidec = measure(svygeidec , subgroup = ~ agegroup , epsilon = 1) ,
    svyjdiv = measure(svyjdiv) ,
    svyjdivdec = measure(svyjdivdec , subgroup = ~ agegroup)
  )

# the logarithms need positive incomes
designs <- lapply(designs , subset , eqincome > 0)

by_domain <- function(m , design , by , covmat)
  do.call(svyby , c(
    list(~ eqincome , by , design , m$FUN) ,
    m$args ,
    list(covmat = covmat)
  ))

test_that("covmat = TRUE only adds the covariances between domains" , {
  for (this_design in names(designs))
    for (this_measure in names(measures)) {
      m <- measures[[this_measure]]
      label <- paste(this_measure , this_design)
      with_covmat <- by_domain(m , designs[[this_design]] , m$by , TRUE)
      without_covmat <- by_domain(m , designs[[this_design]] , m$by , FALSE)
      v <- unname(as.matrix(vcov(with_covmat)))
      se <- unname(unlist(SE(without_covmat)))

      # the estimates and the variances are the same
      expect_equal(coef(with_covmat) , coef(without_covmat) , info = label)
      expect_equal(unname(unlist(SE(with_covmat))) , se , info = label)
      expect_equal(diag(v) , se ^ 2 , info = label)

      # the covariances between the domains are not zero
      domain <- rep(1:2 , length.out = nrow(v))
      expect_gt(max(abs(v[outer(domain , domain , "!=")])) , 0 , label = label)

      # it is a covariance matrix
      expect_true(isSymmetric(v) , info = label)
      expect_gte(min(eigen(v , symmetric = TRUE , only.values = TRUE)$values) ,
                 -1e-8 * max(v) ,
                 label = label)

      # the standard error of a difference between domains uses the covariance
      contrast <- replace(numeric(nrow(v)) , 1:2 , c(1 , -1))
      difference <- svycontrast(with_covmat , contrast)
      expect_equal(as.numeric(SE(difference)) ,
                   sqrt(v[1 , 1] + v[2 , 2] - 2 * v[1 , 2]) ,
                   info = label)
    }
})

test_that("the covariances of linearized and replicate-weighted designs are close" , {
  for (this_measure in names(measures)) {
    m <- measures[[this_measure]]
    correlation <-
      sapply(designs , function(design)
        cov2cor(as.matrix(vcov(
          by_domain(m , design , m$by , TRUE)
        )))[1 , 2])
    expect_lt(abs(diff(correlation)) , 0.15 , label = this_measure)
  }
})

test_that("the covariances between strata are zero without a relative threshold" , {
  for (this_measure in names(measures)) {
    m <- measures[[this_measure]]
    v <- as.matrix(vcov(by_domain(m , designs$linearized , ~ db040 , TRUE)))
    n_domains <- nlevels(x$db040)
    domain <- rep(seq_len(n_domains) , length.out = nrow(v))
    between <- max(abs(v[outer(domain , domain , "!=")])) / max(diag(v))
    if (m$strata)
      expect_lt(between , 1e-12 , label = this_measure)
    else
      expect_gt(between , 1e-6 , label = this_measure)
  }
})

test_that("the covariances of the poverty rate are the ones of svymean" , {
  for (this_design in names(designs)) {
    design <- update(designs[[this_design]] , poor = as.numeric(eqincome < 12000))
    for (by in list(~ sex , ~ agegroup , ~ db040)) {
      rate <- svyby(~ eqincome , by , design , svyfgt , g = 0 , abs_thresh = 12000 , covmat = TRUE)
      reference <- svyby(~ poor , by , design , svymean , covmat = TRUE)
      expect_equal(coef(rate) , coef(reference) , info = this_design)
      expect_equal(unname(vcov(rate)) , unname(vcov(reference)) , info = this_design)
    }
  }
})
