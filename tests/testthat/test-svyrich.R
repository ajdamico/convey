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

# half of the people have an income equal to the line
test_that("people at the threshold are not rich" , {
  x <- small_data()
  x$y5 <- ifelse(seq_len(nrow(x)) %% 2 == 0 , 20000 , x$y)
  share <- sum(x$rb050[x$y5 > 20000]) / sum(x$rb050)
  for (d in small_prepared()[c("linearized" , "replicates")]) {
    d <- update(d , y5 = x$y5)
    expect_equal(as.numeric(coef(svyrich(~ y5 , d , type_measure = "FGTT1" , g = 0 , abs_thresh = 20000))) , share)
    # the median is 20000
    expect_equal(as.numeric(coef(svyiqalpha(~ y5 , d , alpha = 0.5))) , 20000)
    expect_equal(as.numeric(coef(svyrich(~ y5 , d , type_measure = "FGTT1" , g = 0 , type_thresh = "relq" , percent = 1))) , share)
  }
})

test_that("svyrich warns about standard errors that depend on one person" , {
  d <- small_prepared()
  rich <- function(d , g , ...) svyrich(~ y , d , type_measure = "FGTT1" , g = g , ...)
  for (type in c("relq" , "relm")) {
    expect_warning(rich(d$linearized , 0.1 , type_thresh = type) , "just above the threshold")
    for (g in c(0 , 0.5 , 1)) expect_no_warning(rich(d$linearized , g , type_thresh = type))
    expect_no_warning(rich(d$replicates , 0.1 , type_thresh = type))
  }
  expect_no_warning(rich(d$linearized , 0.1 , abs_thresh = 20000))
})
