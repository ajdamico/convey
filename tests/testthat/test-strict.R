# item 14: people with incomes equal to the threshold
skip_on_cran()

z <- 11000

test_that("strict = TRUE is the same as a slightly lower threshold" , {
  # 11000 is an income of the sample
  expect_gt(sum(small_sample()$y1 == z) , 0)
  calls <- list(
    fgt0 = function(d , z , s) svyfgt(~ y1 , d , g = 0 , abs_thresh = z , strict = s) ,
    fgt1 = function(d , z , s) svyfgt(~ y1 , d , g = 1 , abs_thresh = z , strict = s) ,
    fgt2 = function(d , z , s) svyfgt(~ y1 , d , g = 2 , abs_thresh = z , strict = s) ,
    watts = function(d , z , s) svywatts(~ y1 , d , abs_thresh = z , strict = s) ,
    fgtdec = function(d , z , s) svyfgtdec(~ y1 , d , g = 2 , abs_thresh = z , strict = s) ,
    wattsdec = function(d , z , s) svywattsdec(~ y1 , d , abs_thresh = z , strict = s)
  )
  for (k in names(small_ready()))
    for (d in list(small_ready()[[k]] , subset(small_ready()[[k]] , age < 60)))
      for (name in names(calls)) {
        a <- calls[[name]](d , z , TRUE)
        b <- calls[[name]](d , z * (1 - 1e-9) , FALSE)
        expect_equal(unlist(coef(a)) , unlist(coef(b)) , tolerance = 1e-6 , info = paste(k , name))
        expect_equal(vcov(a) , vcov(b) , tolerance = 1e-6 , info = paste(k , name))
      }
})

test_that("strict = TRUE changes who is poor" , {
  x <- small_sample()
  share <- function(poor) sum(x$rb050[poor]) / sum(x$rb050)
  for (d in small_ready()) {
    expect_equal(as.numeric(coef(svyfgt(~ y1 , d , g = 0 , abs_thresh = z))) , share(x$y1 <= z))
    expect_equal(as.numeric(coef(svyfgt(~ y1 , d , g = 0 , abs_thresh = z , strict = TRUE))) , share(x$y1 < z))

    # a relative threshold that is an income of the sample
    median <- as.numeric(coef(svyiqalpha(~ y1 , d , alpha = 0.5)))
    at.median <- function(s , ...) as.numeric(coef(svyarpr(~ y1 , d , percent = 1 , strict = s , ...)))
    expect_equal(at.median(FALSE) , share(x$y1 <= median))
    expect_equal(at.median(TRUE) , share(x$y1 < median))
    expect_equal(as.numeric(coef(svyfgt(~ y1 , d , g = 0 , type_thresh = "relq" , percent = 1 , strict = TRUE))) , at.median(TRUE))

    poor.median <- function(poor) {
      y <- sort(x$y1[poor]) ; w <- x$rb050[poor][order(x$y1[poor])]
      y[which(cumsum(w) >= sum(w) / 2)[1]]
    }
    expect_equal(as.numeric(coef(svypoormed(~ y1 , d , percent = 1 , strict = TRUE))) , poor.median(x$y1 < median))
    expect_equal(as.numeric(coef(svyrmpg(~ y1 , d , percent = 1 , strict = TRUE))) , 1 - poor.median(x$y1 < median) / median)
  }
})

test_that("the components of the decompositions add up" , {
  for (d in small_ready())
    for (s in c(FALSE , TRUE)) {
      a <- unname(unlist(coef(svyfgtdec(~ y1 , d , g = 2 , abs_thresh = z , strict = s))))
      expect_equal(a[1] , a[2] * a[4] ^ 2 * (1 + 2 * a[5]))
      expect_equal(a[2] , as.numeric(coef(svyfgt(~ y1 , d , g = 0 , abs_thresh = z , strict = s))))
      a <- unname(unlist(coef(svywattsdec(~ y1 , d , abs_thresh = z , strict = s))))
      expect_equal(a[1] , a[2] * (a[3] + a[4]))
    }
})

test_that("replicates of the fgt decomposition use the same poor in all the components" , {
  d <- small_ready()$replicates
  for (s in c(FALSE , TRUE)) {
    qq <- svyfgtdec(~ y1 , d , g = 2 , abs_thresh = z , strict = s , return.replicates = TRUE)$replicates
    expect_equal(as.numeric(qq[, 1]) , as.numeric(qq[, 2] * qq[, 4] ^ 2 * (1 + 2 * qq[, 5])))
  }
})
