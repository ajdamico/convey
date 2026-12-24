skip_on_cran()

lines <- list(
  list(type_thresh = "abs" , abs_thresh = 7000) ,
  list(type_thresh = "relq" , percent = 0.6) ,
  list(type_thresh = "relm" , percent = 0.6)
)

for (line in lines) {
  check_measure(
    svywatts ,
    args = line ,
    keep = quote(eqincome > 0) ,
    tolerance = list(se.by = 0.2 , cv.domain = 0.5)
  )

  test_that(paste("svywatts works on unweighted designs -" , line$type_thresh) , {
    do.call(expect_unweighted , c(list(svywatts) , line))
  })
}
