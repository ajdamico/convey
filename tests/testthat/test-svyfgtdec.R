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
      tolerance = c(if (relative) list(se.by = 0.05) , list(cv.domain = 0.05))
    )
  # the first three estimates are the measures of svyfgt() with g , 0 and 1
  for (i in 1:3)
    check_total(dec , svyfgt , args = c(list(g = c(2 , 0 , 1)[i]) , line) , keep = quote(hsize < 7) , position = i)

  # men and women, with a higher absolute threshold
  if (!relative) line$abs_thresh <- 15000
  for (g in 2:3)
    check_measure(
      svyfgtdec ,
      args = c(list(g = g) , line) ,
      by = "rb090" ,
      domain = "male" ,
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

# if nobody is poor in some replicates, only the components that are ratios to the poverty rate
# cannot be computed there
test_that("svyfgtdec with replicates without poor people" , {
  x <- small_data()
  poor <- which(x$y < 9000 & x$age < 60)[1:2]
  d <- update(small_prepared()$replicates , few = seq_along(y) %in% c(poor , which(y > 20000)[1:200]))
  s <- subset(d , few)
  expect_true(any(colSums(weights(s , "analysis")[poor ,]) == 0))
  a <- svyfgtdec(~ y , s , g = 2 , abs_thresh = 9000)
  v <- vcov(a)
  for (i in 1:3) expect_equal(v[i , i] , as.numeric(vcov(svyfgt(~ y , s , g = c(2 , 0 , 1)[i] , abs_thresh = 9000))))
  expect_false(anyNA(v[1:3 , 1:3]))
  expect_true(all(is.na(v[4:5 ,])))
  expect_false(anyNA(coef(a)))
})

test_that("svyfgtdec with a value of g that is not an integer" , {
  for (d in small_prepared()[c("linearized" , "replicates")])
    for (line in list(list(abs_thresh = 12000) , list(type_thresh = "relq"))) {
      a <- do.call(svyfgtdec , c(list(~ y , d , g = 2.5) , line))
      expect_false(anyNA(SE(a)))
      # it is close to the ones of the integers around it
      b <- do.call(svyfgtdec , c(list(~ y , d , g = 2) , line))
      c <- do.call(svyfgtdec , c(list(~ y , d , g = 3) , line))
      expect_lt(coef(a)[[1]] , coef(b)[[1]])
      expect_gt(coef(a)[[1]] , coef(c)[[1]])
      expect_lt(SE(a)[[1]] , SE(b)[[1]])
      expect_gt(SE(a)[[1]] , SE(c)[[1]])
    }
})

test_that("the design effects of the first components of svyfgtdec are the ones of svyfgt" , {
  for (d in small_prepared()[c("linearized" , "replicates")]) for (s in list(d , subset(d , age < 60)))
    for (deff in list(TRUE , "replace")) for (line in list(list(abs_thresh = 9000) , list(type_thresh = "relq"))) {
      one <- function(f , g) attr(do.call(f , c(list(~ y , s , g = g , deff = deff) , line)) , "deff")
      a <- one(svyfgtdec , 2)
      expect_equal(dim(a) , c(5 , 5))
      expect_equal(unname(diag(a))[1:3] , as.numeric(c(one(svyfgt , 2) , one(svyfgt , 0) , one(svyfgt , 1))))
      expect_true(all(is.finite(diag(a))))
    }
})
