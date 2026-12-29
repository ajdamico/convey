skip_on_cran()

# one call of each measure on the incomes above zero, with values of the arguments that the
# other tests do not use, and with na.rm = TRUE
calls <-
  list(
    svyrich = list(svyrich , type_measure = "FGTT1" , g = 1 , abs_thresh = 10000) ,
    svywatts = list(svywatts , abs_thresh = 10000) ,
    svywattsdec = list(svywattsdec , abs_thresh = 10000) ,
    svyfgtdec = list(svyfgtdec , g = 2 , abs_thresh = 10000) ,
    svyfgt = list(svyfgt , g = 0 , abs_thresh = 10000) ,
    svygei = list(svygei , epsilon = 0.5) ,
    svygeidec = list(svygeidec , subgroup = ~ rb090 , epsilon = 0.5) ,
    svyjdiv = list(svyjdiv) ,
    svyjdivdec = list(svyjdivdec , subgroup = ~ rb090) ,
    svyatk = list(svyatk) ,
    svygpg = list(svygpg , sex = ~ rb090) ,
    svyqsr = list(svyqsr) ,
    svypoormed = list(svypoormed) ,
    svyrmpg = list(svyrmpg , thresh = TRUE) ,
    svyrmir = list(svyrmir , age = ~ age , med_old = TRUE) ,
    svyisq = list(svyisq , alpha = 0.2) ,
    svyiqalpha = list(svyiqalpha , alpha = 0.5) ,
    svyarpr = list(svyarpr) ,
    svyarpt = list(svyarpt) ,
    svygini = list(svygini) ,
    svygini.eurostat = list(svygini , estimator = "eurostat") ,
    svyzenga = list(svyzenga) ,
    svyzenga.langel = list(svyzenga , estimator = "langel") ,
    svylorenz = list(svylorenz , quantiles = seq(0 , 1 , 0.05) , alpha = 0.01 , plot = FALSE)
  )

test_that("linearized and replicate designs have the same estimates and close standard errors" , {
  designs <- lapply(list(linearized_design() , replicate_design()) , subset , eqincome > 0)
  for (name in names(calls)) for (na.rm in c(FALSE , TRUE)) {
    x <- calls[[name]]
    results <- lapply(designs , function(d) do.call(x[[1]] , c(list(~ eqincome , quote(d)) , x[-1] , na.rm = na.rm)))
    se <- lapply(results , function(z) sqrt(diag(as.matrix(vcov(z)))))
    estimate <- as.vector(coef(results[[1]]))
    expect_equal(as.vector(coef(results[[2]])) , estimate , info = name)
    # relative to the total in the decompositions, and to the largest value of the curve
    expect_lt(max(abs(se[[1]] - se[[2]])) / max(abs(estimate)) , 0.05 , label = name)
  }
})
