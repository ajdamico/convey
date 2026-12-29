skip_on_cran()

# the functions that compute the measures from the incomes and the weights
CalcGini <- convey:::CalcGini
CalcGini_IF <- convey:::CalcGini_IF
CalcZenga <- convey:::CalcZenga
CalcZenga_IF <- convey:::CalcZenga_IF
CalcLorenz <- convey:::CalcLorenz
computeQuantiles <- convey:::computeQuantiles

# incomes with ties, negative values and weights of zero
sample_incomes <- with_seed(9 , {
  x <- round(rlnorm(3000 , 9 , 1) , -2)
  x[1:20] <- -50
  w <- runif(3000 , 1 , 9)
  w[sample(3000 , 200)] <- 0
  list(x = x , w = w)
})
x <- sample_incomes$x
w <- sample_incomes$w
used <- w > 0

gini_by_hand <- function(x , w) {
  s <- order(x)
  x <- x[s]
  w <- w[s]
  sum((2 * cumsum(w) - 1) * x * w) / (sum(w) * sum(x * w)) - 1
}
# the one of eurostat has the own weight in the place of 1
gini_eurostat_by_hand <- function(x , w) {
  s <- order(x)
  x <- x[s]
  w <- w[s]
  sum((2 * cumsum(w) - w) * x * w) / (sum(w) * sum(x * w)) - 1
}

test_that("the order of the rows does not matter" , {
  o <- order(x)
  expect_equal(CalcGini(x , w) , gini_by_hand(x[used] , w[used]) , tolerance = 1e-12)
  expect_equal(CalcGini(x , w , "eurostat") , gini_eurostat_by_hand(x[used] , w[used]) , tolerance = 1e-12)

  positive <- abs(x)
  p <- order(positive)
  for (estimator in c("barabesi" , "langel")) {
    expect_equal(CalcZenga(positive[p] , w[p] , estimator) , CalcZenga(positive , w , estimator) , tolerance = 1e-12)
    expect_same_scale(CalcZenga_IF(positive , w , estimator)[p] , CalcZenga_IF(positive[p] , w[p] , estimator) , info = estimator)
  }

  for (estimator in c("osier" , "eurostat")) {
    expect_equal(CalcGini(x[o] , w[o] , estimator) , CalcGini(x , w , estimator) , tolerance = 1e-12)
    lin <- CalcGini_IF(x , w , estimator)
    expect_length(lin , length(w))
    expect_true(all(lin[!used] == 0))
    expect_same_scale(lin[o] , CalcGini_IF(x[o] , w[o] , estimator) , info = estimator)
  }
})

test_that("the lorenz curve by hand" , {
  lorenz_by_hand <- function(x , w , p) {
    s <- order(x)
    x <- x[s]
    w <- w[s]
    share <- (p * sum(w) - (cumsum(w) - w)) / w
    sum(w * x * pmin(pmax(share , 0) , 1)) / sum(x * w)
  }
  p <- c(0 , 0.001 , 0.1 , 0.25 , 0.5 , 0.9 , 0.999 , 1)
  hand <- vapply(p , function(q) lorenz_by_hand(x[used] , w[used] , q) , 0)
  expect_equal(as.numeric(CalcLorenz(x , w , p)) , hand , tolerance = 1e-12)
  o <- order(x)
  expect_equal(CalcLorenz(x[o] , w[o] , p) , CalcLorenz(x , w , p) , tolerance = 1e-12)
})

test_that("the replicates by hand" , {
  y <- small_data()$y
  for (d in small_prepared()[c("replicates" , "uncompressed" , "combined")])
    for (s in list(d , subset(d , age < 60))) {
      full <- as.matrix(s$repweights) * s$full_weights
      inside <- as.vector(s$pweights) != 0
      by_replicate <- function(f) apply(full , 2 , f)
      line <- function(v) 0.6 * computeQuantiles(y , v , 0.5)
      median_poor <- function(v) {
        poor <- inside & y <= line(v)
        computeQuantiles(y[poor] , v[poor] , 0.5)
      }
      hand <-
        list(
          gini = by_replicate(function(v) gini_by_hand(y[inside & v > 0] , v[inside & v > 0])) ,
          gini.eurostat = by_replicate(function(v) gini_eurostat_by_hand(y[inside & v > 0] , v[inside & v > 0])) ,
          arpr = by_replicate(function(v) sum(v[inside & y <= line(v)]) / sum(v[inside])) ,
          poormed = by_replicate(median_poor) ,
          rmpg = by_replicate(function(v) 1 - median_poor(v) / line(v))
        )
      for (name in names(hand)) {
        a <- measures()[[name]](~ y , s , return.replicates = TRUE)
        expect_equal(as.numeric(a$replicates) , as.numeric(hand[[name]]) , tolerance = 1e-10 , info = name)
      }
    }
})
