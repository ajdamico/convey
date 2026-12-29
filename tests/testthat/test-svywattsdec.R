skip_on_cran()

lines <- list(
  list(type_thresh = "abs" , abs_thresh = 7000) ,
  list(type_thresh = "relq" , percent = 0.6) ,
  list(type_thresh = "relm" , percent = 0.6)
)

for (line in lines) {
  dec <-
    check_measure(
      svywattsdec ,
      args = line ,
      keep = quote(eqincome > 0 & hsize < 7) ,
      tolerance = list(se.by = 0.2 , cv.domain = 0.5)
    )
  # the first estimate is the measure of svywatts()
  check_total(dec , svywatts , args = line , keep = quote(eqincome > 0 & hsize < 7))
}

test_that("svywattsdec works on unweighted designs" , {
  expect_unweighted(svywattsdec , type_thresh = "abs" , abs_thresh = 600)
  expect_unweighted(svywattsdec , type_thresh = "relq" , percent = 0.8)
  expect_unweighted(svywattsdec , type_thresh = "relm" , percent = 0.8)
})

# if nobody is poor in some replicates, only the components that are ratios to the poverty rate
# cannot be computed there
test_that("svywattsdec with replicates without poor people" , {
  x <- small_data()
  poor <- which(x$y < 9000 & x$age < 60)[1:2]
  d <- update(small_prepared()$replicates , few = seq_along(y) %in% c(poor , which(y > 20000)[1:200]))
  s <- subset(d , few)
  expect_true(any(colSums(weights(s , "analysis")[poor ,]) == 0))
  a <- svywattsdec(~ y , s , abs_thresh = 9000)
  v <- vcov(a)
  expect_equal(v[1 , 1] , as.numeric(vcov(svywatts(~ y , s , abs_thresh = 9000))))
  expect_equal(v[2 , 2] , as.numeric(vcov(svyfgt(~ y , s , g = 0 , abs_thresh = 9000))))
  expect_false(anyNA(v[1:2 , 1:2]))
  expect_true(all(is.na(v[3:4 ,])))
})

test_that("the design effects of the first components of svywattsdec are the ones of the measures" , {
  for (d in small_prepared()[c("linearized" , "replicates")]) for (s in list(d , subset(d , age < 60)))
    for (deff in list(TRUE , "replace")) for (line in list(list(abs_thresh = 9000) , list(type_thresh = "relq"))) {
      one <- function(f , ...) attr(do.call(f , c(list(~ y , s , deff = deff , ...) , line)) , "deff")
      a <- one(svywattsdec)
      expect_equal(dim(a) , c(4 , 4))
      expect_equal(unname(diag(a))[1:2] , as.numeric(c(one(svywatts) , one(svyfgt , g = 0))))
      expect_true(all(is.finite(diag(a))))
    }
})
