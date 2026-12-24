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
      deff = FALSE ,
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
