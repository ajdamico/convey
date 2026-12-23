# item 16: the relative threshold in the result of svyby()
skip_on_cran()

calls <- list(
  fgt = function(d , type , ...) svyby(~ y1 , ~ ag , d , svyfgt , g = 0 , type_thresh = type , percent = 0.6 , ...) ,
  fgtdec = function(d , type , ...) svyby(~ y1 , ~ ag , d , svyfgtdec , g = 2 , type_thresh = type , percent = 0.6 , ...) ,
  watts = function(d , type , ...) svyby(~ y1 , ~ ag , d , svywatts , type_thresh = type , percent = 0.6 , ...) ,
  wattsdec = function(d , type , ...) svyby(~ y1 , ~ ag , d , svywattsdec , type_thresh = type , percent = 0.6 , ...) ,
  rich = function(d , type , ...) svyby(~ y1 , ~ ag , d , svyrich , type_measure = "Cha" , g = 1 , type_thresh = type , percent = 0.6 , ...)
)

test_that("svyby() returns the threshold of the full sample" , {
  for (d in small_ready()) {
    line <- c(relq = as.numeric(coef(svyarpt(~ y1 , d))) , relm = 0.6 * as.numeric(coef(svymean(~ y1 , d))))
    for (type in names(line))
      for (name in names(calls)) {
        a <- calls[[name]](d , type , thresh = TRUE)
        b <- calls[[name]](d , type)
        expect_equal(as.numeric(attr(a , "thresh")) , line[[type]] , info = paste(name , type))
        expect_null(attr(b , "thresh") , info = name)
        expect_equal(coef(a) , coef(b) , info = name)
        expect_equal(SE(a) , SE(b) , info = name)
      }
    a <- svyby(~ y1 , ~ ag , d , svyrmpg , thresh = TRUE)
    expect_equal(as.numeric(attr(a , "thresh")) , line[["relq"]])
  }
})

test_that("with covariances, several variables and an absolute threshold" , {
  for (d in small_ready()) {
    a <- svyby(~ y1 + y2 , ~ ag , d , svyfgt , g = 0 , type_thresh = "relq" , thresh = TRUE , covmat = TRUE)
    expect_equal(attr(a , "thresh") , coef(svyarpt(~ y1 + y2 , d)) , ignore_attr = "statistic")
    expect_equal(dim(vcov(a)) , c(4 , 4))
    a <- svyby(~ y1 , ~ ag , d , svyfgt , g = 0 , abs_thresh = 10000 , thresh = TRUE)
    expect_equal(as.numeric(attr(a , "thresh")) , 10000)
  }
})
