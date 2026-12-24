skip_on_cran()

# the measures of one type, for several g. The tolerances are for the standard errors of the
# linearized and the replicate designs: the full sample, svyby() and one domain
near <- list(se = 0.05 , se.by = 0.1 , cv.domain = 0.05)
far <- list(se.by = 0.2 , cv.domain = 0.5)
check_rich <- function(type_measure , g , line , tolerance , ...)
  for (one in g)
    check_measure(
      svyrich ,
      args = c(list(type_measure = type_measure , g = one) , line) ,
      expected.warning = if (type_measure == "FGTT2") "Brzezinski" ,
      tolerance = tolerance ,
      ...
    )

# absolute thresholds
line <- list(type_thresh = "abs" , abs_thresh = 10000)
check_rich("Cha" , c(0.5 , 1) , line , near)
check_rich("FGTT1" , 0:1 , line , near)
check_rich("FGTT2" , 2:3 , line , near)

line <- list(type_thresh = "abs" , abs_thresh = 20000)
check_rich("Cha" , c(0.5 , 2 , 3) , line , far)
check_rich("FGTT1" , 0:1 , line , far)
check_rich("FGTT2" , c(1.5 , 2) , line , far)

# relative thresholds
for (type_thresh in c("relq" , "relm")) {
  line <- list(type_thresh = type_thresh)
  check_rich("Cha" , c(0.5 , 1) , line , near)
  check_rich("Cha" , 2:3 , line , far)
  check_rich("FGTT2" , 2:3 , line , list(se = 0.05 , se.by = 0.1 , cv.domain = 0.5))
  check_rich("FGTT2" , 1.5 , line , far)
}
check_rich("FGTT1" , 0:1 , list(type_thresh = "relq") , near)
check_rich("FGTT1" , 0:1 , list(type_thresh = "relm" , bandwidth = "N") , near)
# with the default bandwidth. hsize == 9 has 18 people in 2 households, too few to estimate
# a density
check_rich("FGTT1" , 0:1 , list(type_thresh = "relm") , near , keep.by = quote(hsize != 9))

lines <- list(
  list(type_thresh = "abs" , abs_thresh = 500) ,
  list(type_thresh = "abs" , abs_thresh = 600) ,
  list(type_thresh = "relq") ,
  list(type_thresh = "relm")
)
for (line in lines)
  test_that(paste(c("svyrich works on unweighted designs -" , unlist(line)) , collapse = " ") , {
    unweighted <- function(type_measure , g)
      do.call(expect_unweighted , c(list(svyrich , type_measure = type_measure , g = g) , line))
    for (g in c(0.5 , 1 , 2 , 3)) unweighted("Cha" , g)
    for (g in 0:1) unweighted("FGTT1" , g)
    for (g in c(1.5 , 2 , 3)) expect_warning(unweighted("FGTT2" , g) , "Brzezinski")
  })
