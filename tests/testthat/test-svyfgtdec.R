skip_on_cran()

lines <- list(
  list(type_thresh = "abs" , abs_thresh = 7000) ,
  list(type_thresh = "relq" , percent = 0.6) ,
  list(type_thresh = "relm" , percent = 0.6)
)

for (line in lines) {
  relative <- line$type_thresh != "abs"
  dec <-
    check_measure(
      svyfgtdec ,
      args = c(list(g = 2) , line) ,
      keep = quote(hsize < 7) ,
      deff = FALSE ,
      tolerance = c(if (relative) list(se.by = 0.05) , list(cv.domain = 0.05))
    )
  # the first three estimates are the measures of svyfgt() with g , 0 and 1
  for (i in 1:3)
    check_total(dec , svyfgt , args = c(list(g = c(2 , 0 , 1)[i]) , line) , keep = quote(hsize < 7) , position = i)

  test_that(paste("svyfgtdec has no design effects -" , line$type_thresh) , {
    for (design in list(linearized_design() , replicate_design()))
      expect_error(do.call(svyfgtdec , c(list(~ eqincome , design , g = 2 , deff = TRUE) , line)))
  })

  # men and women, with a higher absolute threshold
  if (!relative) line$abs_thresh <- 15000
  for (g in 2:3)
    check_measure(
      svyfgtdec ,
      args = c(list(g = g) , line) ,
      by = "rb090" ,
      domain = "male" ,
      deff = FALSE ,
      tolerance = list(cv.domains = 0.05 , cv.domain = 0.05)
    )
}

test_that("svyfgtdec works on unweighted designs" , {
  for (g in 2:3) {
    expect_unweighted(svyfgtdec , g = g , type_thresh = "abs" , abs_thresh = 600)
    expect_unweighted(svyfgtdec , g = g , type_thresh = "relq" , percent = 1)
    expect_unweighted(svyfgtdec , g = g , type_thresh = "relm" , percent = 1)
  }
})
