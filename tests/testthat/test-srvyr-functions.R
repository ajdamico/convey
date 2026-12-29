# functions of the srvyr package give, on a design prepared with convey_prep, the same
# results as on the original design, and filter() does the same as subset().

skip_on_cran()
skip_if_not_installed("srvyr")
skip_if_not_installed("laeken")

library(survey)
data(eusilc , package = "laeken")
names(eusilc) <- tolower(names(eusilc))

set.seed(1)
linearized <- svydesign(ids = ~rb030 , strata = ~db040 , weights = ~rb050 , data = eusilc)
designs <-
  list(
    linearized = linearized ,
    replicate = as.svrepdesign(linearized , type = "bootstrap" , replicates = 20)
  )

filter <- srvyr::filter
summarise <- srvyr::summarise
group_by <- srvyr::group_by
unweighted <- srvyr::unweighted
survey_mean <- srvyr::survey_mean
n <- srvyr::n

for (type in names(designs)) {
  original <- srvyr::as_survey(designs[[type]])
  prepared <- convey_prep(original)
  same <- function(f) expect_equal(as.data.frame(f(prepared)) , as.data.frame(f(original)))

  test_that(paste("means and counts of srvyr are the same with convey_prep:" , type) , {
    same(function(d) summarise(filter(d , age > 60) , m = survey_mean(eqincome) , a = n() , b = unweighted(n())))
    same(function(d) summarise(group_by(d , rb090) , m = survey_mean(eqincome) , a = n() , b = unweighted(n())))
    # groups without rows in the domain
    same(function(d) summarise(group_by(filter(d , db040 %in% c("Tyrol" , "Vienna")) , db040) , m = survey_mean(eqincome) , b = unweighted(n())))
    # the mean of the second condition is the one of the domain
    same(function(d) summarise(filter(filter(d , age > 60) , eqincome > mean(eqincome)) , b = unweighted(n())))
  })

  test_that(paste("filter() gives the domain of subset():" , type) , {
    a <- filter(prepared , age > 60)
    b <- subset(convey_prep(designs[[type]]) , age > 60)
    eurostat <- function(...) svygini(... , estimator = "eurostat")
    for (f in list(svygini , eurostat , svyarpr , svyarpt , svypoormed)) {
      expect_equal(coef(f(~eqincome , a)) , coef(f(~eqincome , b)))
      expect_equal(SE(f(~eqincome , a)) , SE(f(~eqincome , b)))
    }
  })

  test_that(paste("relative thresholds are not computed from one group:" , type) , {
    measure <- function(x , f) {
      design <- srvyr::set_survey_vars(srvyr::cur_svy() , x)
      coef(f(~`__SRVYR_TEMP_VAR__` , design))[[1]]
    }
    groups <- group_by(prepared , rb090)
    expect_error(summarise(groups , a = measure(eqincome , svyarpr)) , "relative threshold")
    eurostat <- function(...) svygini(... , estimator = "eurostat")
    for (f in list(svygini , eurostat))
      expect_equal(
        summarise(groups , a = measure(eqincome , f))$a ,
        as.vector(coef(svyby(~eqincome , ~rb090 , convey_prep(designs[[type]]) , f)))
      )
  })
}
