skip_on_cran()

m <- measures()
# methods of replicate designs that return the linearized variable
only.linearized.designs <- c("arpt" , "arpr" , "poormed" , "rmpg" , "rmir" , "gpg" , "iqalpha")

test_that("rows of the linearized variables and of the influence functions" , {
  n <- nrow(small_data())
  outside <- small_data()$age >= 60
  for (k in names(small_prepared())) for (name in names(m)) {
    s <- subset(small_prepared()[[k]] , age < 60)
    if (has_replicates(s) && name %in% only.linearized.designs) next
    info <- paste(k , name)
    a <- m[[name]](~ y , s , linearized = TRUE)
    lin <- attr(a , "linearized")
    expect_equal(nrow(lin) , n , info = info)
    expect_equal(as.integer(attr(a , "index")) , seq_len(n) , info = info)
    # only the part of a relative threshold is not zero outside the domain
    if (is_relative_measure(name)) expect_true(any(lin[outside ,] != 0) , info = info)
    else expect_true(all(lin[outside ,] == 0) , info = info)

    if (!has_replicates(s)) {
      influence <- attr(m[[name]](~ y , s , influence = TRUE) , "influence")
      full <- weights(small_prepared()[[k]] , "sampling")
      expect_same_scale(as.numeric(influence) , as.numeric(lin * full) , 1e-8 , info = info)
      v <- svyrecvar(influence , s$cluster , s$strata , s$fpc , postStrata = s$postStrata)
      expect_same_scale(as.vector(vcov(a)) , as.vector(v) , info = info)
    }
  }
})

test_that("replicates of the estimates" , {
  for (k in c("replicates" , "combined")) for (name in names(m)) {
    s <- subset(small_prepared()[[k]] , age < 60)
    a <- m[[name]](~ y , s , return.replicates = TRUE)
    info <- paste(k , name)
    expect_equal(NROW(a$replicates) , 20 , info = info)
    v <- svrVar(a$replicates , s$scale , s$rscales , mse = s$mse , coef = coef(a))
    expect_same_scale(as.vector(vcov(a)) , as.vector(v) , info = info)
  }
})

test_that("design effects are ratios to the variance of a simple random sample" , {
  d <- small_prepared()$linearized
  N <- sum(weights(d))
  n <- nrow(d)
  for (name in c("gini" , "gini.eurostat" , "isq" , "qsr" , "atk" , "gei" , "jdiv" , "fgt.abs" , "watts.abs")) {
    a <- m[[name]](~ y , d , deff = TRUE , linearized = TRUE)
    v <- svyvar(~ lin , update(small_design() , lin = as.vector(attr(a , "linearized"))))
    srs <- as.vector(v) * N ^ 2 / n * (1 - n / N)
    expect_equal(as.numeric(deff(a)) , as.numeric(vcov(a)) / srs , info = name , tolerance = 1e-6)
  }
})
