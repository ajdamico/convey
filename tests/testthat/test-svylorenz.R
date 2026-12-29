skip_on_cran()

# the curve is close to 0 at the quantile 0.1, which is where the tolerances are taken from
check_measure(
  svylorenz ,
  args = list(plot = FALSE) ,
  keep = quote(eqincome > 0) ,
  by = "rb090" ,
  domain = "male" ,
  tolerance = list(cv = 0.0068 , se.by = 0.0072 , cv.domain = 0.05)
)

test_that("svylorenz works on unweighted designs" , expect_unweighted(svylorenz , plot = FALSE))

test_that("svylorenz draws the curve in domains" , {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  design <- small_prepared()$linearized
  a <- svyby(~ y , ~ db040 , design , svylorenz , quantiles = c(0.25 , 0.5))
  b <- svyby(~ y , ~ db040 , design , svylorenz , quantiles = c(0.25 , 0.5) , plot = FALSE)
  expect_equal(coef(a) , coef(b))
  expect_equal(SE(a) , SE(b))
})

### several variables ---------------------------------------------------------

p <- c(0.2 , 0.5 , 0.9)
curves <- function(formula , design , ...) svylorenz(formula , design , quantiles = p , plot = FALSE , ...)
both_names <- paste0(rep(c("y1" , "y2") , each = 3) , ".L(" , p , ")")
# the estimates of the first and of the second variable
one <- 1:3
two <- 4:6

test_that("each curve is the one of the call with one variable" , {
  for (k in names(small_ready()))
    for (d in list(small_ready()[[k]] , subset(small_ready()[[k]] , age < 60))) {
      a <- curves(~ y1 + y2 , d , deff = TRUE)
      expect_named(coef(a) , both_names)
      expect_equal(dimnames(vcov(a)) , list(both_names , both_names))
      expect_true(isSymmetric(vcov(a)))
      for (v in 1:2) {
        b <- curves(list(~ y1 , ~ y2)[[v]] , d , deff = TRUE)
        i <- list(one , two)[[v]]
        expect_named(coef(b) , paste0("L(" , p , ")"))
        expect_equal(unname(coef(a)[i]) , unname(coef(b)) , tolerance = 1e-12 , info = k)
        expect_same_scale(unname(vcov(a)[i , i]) , unname(vcov(b)) , 1e-10 , info = k)
        expect_equal(as.numeric(deff(a)[i]) , as.numeric(deff(b)) , info = k)
        for (scale in c("linearized" , "influence" , "hampel" , "rif"))
          expect_equal(
            unname(attr(curves(~ y1 + y2 , d , return.if = scale) , scale)[, i]) ,
            unname(attr(curves(list(~ y1 , ~ y2)[[v]] , d , return.if = scale) , scale)) ,
            info = paste(k , scale)
          )
      }
    }
})

test_that("the difference between two curves, by hand" , {
  # at each quantile, from the linearized variables or from the replicates
  for (d in lapply(small_ready() , subset , age < 60)) {
    a <- curves(~ y1 + y2 , d)
    for (i in one) {
      contrast <- replace(numeric(6) , c(one[i] , two[i]) , c(1 , -1))
      difference <- svycontrast(a , contrast)
      if (has_replicates(d)) {
        z <- curves(~ y1 + y2 , d , return.replicates = TRUE)$replicates
        expect_equal(dim(z) , c(30 , 6) , ignore_attr = TRUE)
        by.hand <- survey::svrVar(z[, one[i]] - z[, two[i]] , d$scale , d$rscales , mse = d$mse , coef = coef(difference)[[1]])
      } else {
        z <- attr(curves(~ y1 + y2 , d , influence = TRUE) , "influence")
        by.hand <- survey::svyrecvar(z[, one[i]] - z[, two[i]] , d$cluster , d$strata , d$fpc , postStrata = d$postStrata)
      }
      expect_equal(coef(difference)[[1]] , coef(a)[[one[i]]] - coef(a)[[two[i]]])
      expect_same_scale(as.numeric(vcov(difference)) , as.numeric(by.hand))
    }
    # the curve does not depend on the unit of the incomes, so this difference has no error
    same <- curves(~ y1 + y3 , update(d , y3 = 5 * y1))
    expect_equal(unname(coef(same)[one]) , unname(coef(same)[two]))
    expect_equal(as.numeric(SE(svycontrast(same , c(0 , 1 , 0 , 0 , -1 , 0)))) , 0 , tolerance = 1e-8)
  }
})

test_that("a problem in one variable does not change the others" , {
  for (d in small_ready()) {
    b <- curves(~ y2 , d)
    # a missing income
    e <- update(d , y1 = ifelse(age < 5 , NA , y1))
    a <- curves(~ y1 + y2 , e)
    expect_true(all(is.na(coef(a)[one])) && all(is.na(vcov(a)[one ,])))
    expect_equal(unname(coef(a)[two]) , unname(coef(b)))
    expect_same_scale(unname(vcov(a)[two , two]) , unname(vcov(b)))
    # each variable leaves out its own missing values
    a <- curves(~ y1 + y2 , e , na.rm = TRUE)
    first <- curves(~ y1 , e , na.rm = TRUE)
    expect_equal(unname(coef(a)) , unname(c(coef(first) , coef(b))))
    expect_same_scale(unname(vcov(a)[one , one]) , unname(vcov(first)))
    expect_same_scale(unname(vcov(a)[two , two]) , unname(vcov(b)))
    # all the incomes are missing
    a <- curves(~ y1 + y2 , update(d , y1 = NA_real_) , na.rm = TRUE)
    expect_true(all(is.na(coef(a)[one])))
    expect_same_scale(unname(vcov(a)[two , two]) , unname(vcov(b)))
  }
})

test_that("a variable that is missing in some replicates" , {
  d <- small_ready()$replicates
  few <- small_sample()$rb030[1:2]
  d <- update(d , y1 = ifelse(rb030 %in% few , y1 , NA))
  empty <- sum(colSums(as.matrix(d$repweights)[1:2 ,]) == 0)
  expect_gt(empty , 0)
  message <- paste(empty , "replicates gave NA")
  expect_warning(first <- curves(~ y1 , d , na.rm = TRUE) , message)
  a <- suppressWarnings(curves(~ y1 + y2 , d , na.rm = TRUE))
  expect_false(anyNA(vcov(a)))
  expect_same_scale(unname(vcov(a)[one , one]) , unname(vcov(first)))
  expect_same_scale(unname(vcov(a)[two , two]) , unname(vcov(curves(~ y2 , d))))
})

test_that("svyby(), with missing incomes too" , {
  for (d in small_ready()) {
    a <- svyby(~ y1 + y2 , ~ rb090 , d , svylorenz , quantiles = p , plot = FALSE , covmat = TRUE)
    expect_length(coef(a) , 12)
    for (z in levels(small_sample()$rb090)) {
      i <- by_domain(a , "rb090" , z)
      b <- curves(~ y1 + y2 , eval(bquote(subset(d , rb090 == .(z)))))
      expect_equal(unname(coef(a)[i]) , unname(coef(b)))
      expect_same_scale(unname(vcov(a)[i , i]) , unname(vcov(b)))
    }
  }
  # this gave an error in linearized designs
  d <- update(small_ready()$linearized , y1 = ifelse(rb090 == "male" & age < 5 , NA , y1))
  a <- svyby(~ y1 , ~ rb090 , d , svylorenz , quantiles = p , plot = FALSE , covmat = TRUE)
  expect_true(all(is.na(coef(a)[by_domain(a , "rb090" , "male")])))
  expect_false(anyNA(diag(vcov(a))[by_domain(a , "rb090" , "female")]))
})

test_that("several variables in database-backed designs" , {
  skip_if_not_installed("RSQLite")
  formula <- ~ eqincome + py010n
  with_database("eusilc" , function(linearized , replicates) {
    a <- list(curves(formula , linearized_design() , na.rm = TRUE) , curves(formula , replicate_design() , na.rm = TRUE))
    b <- list(curves(formula , linearized , na.rm = TRUE) , curves(formula , replicates , na.rm = TRUE))
    for (i in 1:2) expect_same_estimates(a[[i]] , b[[i]])
    expect_equal(coef(a[[1]]) , coef(a[[2]]))
    # the curve of py010n is zero in the first quantile
    expect_lt(max(abs(SE(a[[1]]) - SE(a[[2]]))) , 0.2 * max(SE(a[[1]])))
  })
})

test_that("the graph of several curves" , {
  # what is drawn, from the commands sent to the graphics device
  drawn <- function(...) {
    file <- tempfile(fileext = ".svg")
    on.exit(unlink(file))
    grDevices::pdf(NULL)
    grDevices::dev.control("enable")
    a <- svylorenz(... , quantiles = p)
    commands <- grDevices::recordPlot()[[1]]
    grDevices::dev.off()
    names <- vapply(commands , function(z) as.character(z[[2]][[1]]$name)[1] , "")
    list(result = a , count = function(name) sum(names == name))
  }
  for (d in small_ready()) {
    a <- drawn(~ y1 + y2 , d)
    expect_equal(a$count("C_plot_new") , 1)
    # one band and one set of points for each variable
    expect_equal(a$count("C_polygon") , 2)
    expect_same_estimates(a$result , curves(~ y1 + y2 , d))
    # the legend is text
    expect_gt(a$count("C_text") , drawn(~ y1 , d)$count("C_text"))
    # a curve that cannot be computed is not drawn
    expect_equal(drawn(~ y1 + y2 , update(d , y1 = ifelse(age < 5 , NA , y1)))$count("C_polygon") , 1)

    expect_silent(drawn(~ y1 + y2 , d , curve.col = c("blue" , "orange") , empirical = TRUE))
    expect_silent(drawn(~ y1 + y2 , d , curve.col = "blue"))
    expect_error(curves(~ y1 + y2 , d , curve.col = c("blue" , "orange" , "red")) , NA)
    grDevices::pdf(NULL)
    expect_error(svylorenz(~ y1 + y2 , d , curve.col = c("blue" , "orange" , "red")) , "one color for each variable")
    grDevices::dev.off()
  }
})

test_that("the intervals in the graph have the level 1 - alpha" , {
  for (d in small_ready()) for (alpha in c(0.05 , 0.01)) {
    grDevices::pdf(NULL)
    grDevices::dev.control("enable")
    a <- svylorenz(~ y1 , d , quantiles = p , alpha = alpha)
    commands <- grDevices::recordPlot()[[1]]
    grDevices::dev.off()
    names <- vapply(commands , function(z) as.character(z[[2]][[1]]$name)[1] , "")
    # the vertical coordinates of the band: the lower limits, and the upper ones in reverse
    y <- commands[[which(names == "C_polygon")]][[2]][[3]]
    z <- c("0.05" = 1.959964 , "0.01" = 2.575829)[[as.character(alpha)]]
    expect_equal(y[1:3] , unname(coef(a) - z * SE(a)) , tolerance = 1e-6)
    expect_equal(y[5:7] , rev(unname(coef(a) + z * SE(a))) , tolerance = 1e-6)
  }
})

test_that("the points, the empirical curve and the line of the graph" , {
  # y1 and y2 have different weights, because of the missing incomes, and the weights are unequal
  x <- small_sample()[1:200 ,]
  x$weight <- x$rb050 * seq(1 , 5 , length.out = 200)
  x$y2[1:20] <- NA
  d <- svydesign(ids = ~ 1 , weights = ~ weight , data = x)
  shares <- c(0.05 , 0.5 , 0.95)
  record <- function(...) {
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())
    grDevices::dev.control("enable")
    a <- svylorenz(~ y1 + y2 , d , quantiles = shares , na.rm = TRUE , empirical = TRUE , ...)
    commands <- grDevices::recordPlot()[[1]]
    names <- vapply(commands , function(z) as.character(z[[2]][[1]]$name)[1] , "")
    xy <- lapply(commands[names == "C_plotXY"] , function(z) z[[2]][[2]])
    # the first one is the empty graph
    list(result = a , xy = xy[lengths(lapply(xy , `[[` , "x")) > 0] , line = lapply(commands[names == "C_abline"] , `[[` , 2))
  }
  # other arguments are for the graph, and used to draw a horizontal line
  for (dots in list(list() , list(cex = 0.5) , list(main = "title"))) {
    expect_silent(a <- do.call(record , dots))
    # one line for each variable, with an intercept and a slope, and no height of a horizontal line
    expect_length(a$line , 2)
    for (line in a$line) {
      expect_equal(as.numeric(unlist(line[2:3])) , c(0 , 1))
      expect_null(line[[4]])
    }
    # for each variable, the empirical curve and then the points
    expect_length(a$xy , 4)
    for (v in 1:2) {
      y <- x[[c("y1" , "y2")[v]]]
      o <- order(y , na.last = NA)
      w <- x$weight[o]
      expect_equal(a$xy[[2 * v - 1]]$x , cumsum(w) / sum(w))
      expect_equal(a$xy[[2 * v - 1]]$y , cumsum(w * y[o]) / sum(w * y[o]))
      expect_equal(a$xy[[2 * v]]$x , shares)
      expect_equal(a$xy[[2 * v]]$y , unname(coef(a$result)[3 * (v - 1) + 1:3]))
    }
  }
})

test_that("quantiles at the exact share of a person" , {
  # with these weights, the position of the quantile could be lost by rounding
  for (weight in c(123.456 , 1 / 3 , 0.1)) for (n in seq(100 , 400 , 20)) {
    y <- with_seed(n , rlnorm(n))
    d <- svydesign(ids = ~ 1 , weights = rep(weight , n) , data = data.frame(y))
    expect_silent(a <- svylorenz(~ y , d , plot = FALSE , linearized = TRUE))
    b <- svylorenz(~ y , svydesign(ids = ~ 1 , weights = rep(1 , n) , data = data.frame(y)) , plot = FALSE , linearized = TRUE)
    expect_equal(coef(a) , coef(b))
    expect_equal(as.numeric(SE(a)) , as.numeric(SE(b)))
    expect_same_scale(weight * attr(a , "linearized") , attr(b , "linearized"))
  }
})

test_that("the linearized variable, by hand" , {
  x <- small_sample()
  for (d in small_ready()) for (inside in list(rep(TRUE , nrow(x)) , x$age < 60)) {
    a <- svylorenz(~ y2 , subset(d , inside) , quantiles = p , plot = FALSE , linearized = TRUE)
    y <- x$y2[inside]
    w <- x$rb050[inside]
    o <- order(y)
    N <- sum(w)
    Y <- sum(w * y)
    for (i in one) {
      # quantile interpolated between the incomes of two people
      upto <- cumsum(w[o])
      k <- which(upto >= p[i] * N)[1]
      before <- c(0 , upto)[k]
      part <- (p[i] * N - before) / w[o][k]
      q <- y[o][k - 1] + (y[o][k] - y[o][k - 1]) * part
      share <- (sum((w * y)[o][seq_len(k - 1)]) + y[o][k] * (p[i] * N - before)) / Y
      z <- ((y - q) * (y <= q) + p[i] * q - y * share) / Y
      expect_equal(coef(a)[[i]] , share)
      expect_same_scale(unname(attr(a , "linearized")[, i]) , replace(numeric(nrow(x)) , inside , z))
    }
  }
})

test_that("invalid arguments" , {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  for (d in small_ready()) {
    for (quantiles in list(-0.1 , 1.2 , NA , "0.5" , numeric(0) , NULL , c(0.5 , 2)))
      expect_error(svylorenz(~ y1 , d , quantiles = quantiles) , "quantiles= must be numbers between 0 and 1")
    # larger than one only by rounding
    expect_equal(coef(svylorenz(~ y1 , d , quantiles = 1 + 2e-16 , plot = FALSE))[[1]] , 1)
    expect_error(svylorenz(~ y1 , d , xlim = c(0 , 1)) , "xlim=, ylim=, and col=")
    expect_error(svylorenz(~ y1 , d , ylim = c(0 , 1)) , "xlim=, ylim=, and col=")
    expect_error(svylorenz(~ y1 , d , col = "blue") , "xlim=, ylim=, and col=")
  }
})

test_that("svylorenz with an income that is infinite" , {
  x <- small_data()
  x$inf <- replace(x$y , 1 , Inf)
  for (d in lapply(list(small_design(x) , small_replicates(small_design(x))) , convey_prep)) {
    a <- svylorenz(~ inf , d , quantiles = c(0.2 , 0.5) , plot = FALSE)
    expect_true(all(is.na(c(coef(a) , SE(a)))))
  }
})
