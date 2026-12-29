skip_on_cran()

# samples of several distributions, some of them with zeros, and three kinds of weights
incomes <- c("beta_050_050" , "beta_500_100" , "beta_100_300" , "beta_200_200" , "beta_200_500" , "pois1" , "pois100")
distributions <- function(n)
  with_seed(n , data.frame(
    unweighted = rep(1 , n) ,
    binomial = rbinom(n , 1 , 0.5) ,
    uniform = runif(n) ,
    beta_050_050 = rbeta(n , 0.5 , 0.5) ,
    beta_500_100 = rbeta(n , 5 , 1) ,
    beta_100_300 = rbeta(n , 1 , 3) ,
    beta_200_200 = rbeta(n , 2 , 2) ,
    beta_200_500 = rbeta(n , 2 , 5) ,
    pois1 = as.numeric(rpois(n , 1)) ,
    pois100 = as.numeric(rpois(n , 100)) ,
    sex = ifelse(rbinom(n , 1 , 0.5) == 1 , "male" , "female") ,
    age = as.numeric(sample(0:99 , n , replace = TRUE))
  ))

functions <-
  list(
    arpr = list(svyarpr) , rmir = list(svyrmir , age = ~ age) , qsr = list(svyqsr) , arpt = list(svyarpt) ,
    atk = list(svyatk) , gini = list(svygini) , zenga = list(svyzenga) ,
    zenga.langel = list(svyzenga , estimator = "langel") ,
    gini.eurostat = list(svygini , estimator = "eurostat") , gpg = list(svygpg , sex = ~ sex) ,
    fgt = list(svyfgt , g = 0 , type_thresh = "abs" , abs_thresh = 10000) ,
    iqalpha = list(svyiqalpha , alpha = 0.5) , isq = list(svyisq , alpha = 0.5) ,
    poormed = list(svypoormed) , gei = list(svygei) , rmpg = list(svyrmpg) ,
    lorenz = list(svylorenz , plot = FALSE) , jdiv = list(svyjdiv) ,
    rich = list(svyrich , type_measure = "FGTT1" , g = 1 , type_thresh = "abs" , abs_thresh = 30000) ,
    watts = list(svywatts , type_thresh = "abs" , abs_thresh = 10000)
  )
# need positive incomes
positive <- c("gei" , "atk" , "jdiv")

for (n in c(50 , 1000)) for (weight in c("unweighted" , "binomial" , "uniform")) {
  x <- distributions(n)
  linearized <- convey_prep(svydesign(~ 1 , data = x , weights = stats::reformulate(weight)))
  replicates <- convey_prep(with_seed(n , as.svrepdesign(linearized , type = "bootstrap" , replicates = 50)))
  for (name in names(functions))
    test_that(paste0("svy" , name , ", " , n , " rows, " , weight , " weights") , {
      for (income in incomes) {
        l <- linearized
        r <- replicates
        if (name %in% positive) {
          l <- eval(bquote(subset(l , .(as.name(income)) > 0)))
          r <- eval(bquote(subset(r , .(as.name(income)) > 0)))
        }
        run <- function(design)
          do.call(functions[[name]][[1]] , c(list(stats::reformulate(income) , quote(design)) , functions[[name]][-1]))
        # there are poor people, but all of them have incomes of zero
        zeros <- name %in% c("rmpg" , "poormed") && income == "pois1"
        no.poor <- coef(svyarpt(stats::reformulate(income) , l)) < min(x[x[[weight]] > 0 , income])

        if (name %in% c("rmpg" , "poormed") && no.poor) {
          expect_identical(as.numeric(coef(without_warning(run(l) , "zero records"))) , NA_real_ , info = income)
        } else if (zeros) {
          a <- without_warning(run(l) , "incomes of zero")
          expect_identical(as.numeric(coef(a)) , if (name == "rmpg") 1 else 0 , info = income)
          expect_true(is.na(SE(a)) , info = income)
          expect_identical(as.numeric(coef(run(r))) , as.numeric(coef(a)) , info = income)
        } else if (name %in% c("watts" , "qsr") && income == "pois1") {
          # zero incomes
          expect_error(run(l) , info = income)
        } else {
          a <- run(l)
          b <- run(r)
          expect_true(is.numeric(coef(a)) , info = income)
          expect_false(anyNA(coef(a)) , info = income)
          expect_equal(coef(a) , coef(b) , info = income)
          # small samples can be unstable
          if (n > 50 && all(coef(a) * 0.5 > SE(a)))
            expect_true(all(abs(SE(a) - SE(b)) <= max(coef(a)) * 0.3) , info = income)
        }
      }
    })
}
