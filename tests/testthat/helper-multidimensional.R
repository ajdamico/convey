# data and designs of the tests of the multidimensional measures

# the small sample, with one variable of each type and missing values in two of them
afc_data <- function()
  once("afc data" , {
    x <- small_data()
    n <- nrow(x)
    with_seed(11 , {
      x$z <- 9000 + 4000 * runif(n)
      x$wealth <- x$y * exp(rnorm(n , 0 , 0.5))
      x$school <- ordered(sample(c("none" , "primary" , "secondary") , n , TRUE) , c("none" , "primary" , "secondary"))
      x$nowater <- runif(n) < 0.2
      x$binary <- as.numeric(!x$nowater)
      x$water <- factor(sample(c("well" , "river" , "pipe") , n , TRUE , c(0.1 , 0.1 , 0.8)))
      x$school.na <- replace(x$school , sample(n , 80) , NA)
      x$water.na <- replace(x$water , sample(n , 60) , NA)
    })
    x
  })

afc_designs <- function()
  once("afc designs" , {
    d <- small_design(afc_data())
    list(
      linearized = convey_prep(d) ,
      poststratified = convey_prep(small_poststratified(d)) ,
      replicates = convey_prep(small_replicates(d))
    )
  })

afc_dimensions <- function(...)
  multidimensional(
    list(y = 10000 , school = "primary" , nowater = TRUE , water = list(deprived = c("well" , "river"))) , ...
  )
relq <- function(...) list(type_thresh = "relq" , ...)

quietly <- function(expr) suppressMessages(suppressWarnings(expr , classes = "convey_experimental"))

# estimates and covariances, without names
numbers <- function(x) unname(c(coef(x) , as.vector(vcov(x))))

# calls compared with the function of the branch svyafc, whose results are in
# reference-svyafc.rds. its weights add up to 1, and so does the scale of its k.
branch_cases <- function() {
  cases <- expand.grid(design = c("linearized" , "replicates") , domain = c("all" , "old") , k = c(0.3 , 0.5 , 1) , g = 0:2 , stringsAsFactors = FALSE)
  numeric <- cbind(cases , variables = "numeric")
  mixed <- cbind(cases[cases$g == 0 ,] , variables = "mixed")
  rbind(numeric , mixed)
}
branch_thresholds <- list(
  numeric = list(y = 10000 , wealth = 9000) ,
  mixed = list(y = 10000 , wealth = 9000 , school.na = "secondary")
)
branch_weights <- list(numeric = c(0.5 , 0.5) , mixed = c(0.5 , 0.25 , 0.25))
branch_design <- function(case) {
  d <- afc_designs()[[case$design]]
  if (case$domain == "old") subset(d , ag == "old") else d
}

# linearized variables of the measures, written by hand, without functions of the package.
#   dims     one list for each dimension: a logical variable, d, or the values y with a
#            threshold t and, if it is relative, the linearized variable of the threshold, dt
#   w        weights of the domain. fun is a function of the count
# returns a list with the values and the linearized variables of H, A, the index and the
# contributions of the dimensions
afc_by_hand <- function(dims , weights , k , g , w , fun = identity) {
  share <- weights / sum(weights)
  known <- vapply(dims , function(z) !is.na(if (is.null(z[["d"]])) z$y else z[["d"]]) , logical(length(w)))
  D <- vapply(dims , function(z) if (is.null(z[["d"]])) 1 * (z$y < z$t) else 1 * z[["d"]] , numeric(length(w)))
  D[!known] <- 0
  gaps <- D
  if (g > 0) for (j in seq_along(dims)) gaps[known[, j] , j] <- (D[, j] * (1 - dims[[j]]$y / dims[[j]]$t) ^ g)[known[, j]]
  # one row for each person: poor, count, index and the part of each dimension
  person <- function(D , gaps) {
    count <- drop(D %*% share)
    poor <- 1 * (count > 1e-9 & count * sum(weights) > k - 1e-9)
    parts <- sweep(gaps , 2 , share , "*") * poor
    cbind(poor , poor * count , if (g > 0) rowSums(parts) else poor * fun(count) , parts)
  }
  h <- person(D , gaps)
  N <- sum(w)
  means <- colSums(w * h) / N
  lin <- (w != 0) * sweep(h , 2 , means) / N
  for (j in seq_along(dims)) if (!is.null(dims[[j]]$dt)) {
    y <- dims[[j]]$y
    t <- dims[[j]]$t
    these <- known[, j] & w != 0
    # who becomes deprived at the threshold, with a gap of zero
    set <- function(X , value) replace(X , cbind(seq_along(w) , j) , value)
    jump <- person(set(D , 1) , set(gaps , 1 * (g == 0))) - person(set(D , 0) , set(gaps , 0))
    v <- w[these]
    s <- sqrt(sum(v * (y[these] - sum(v * y[these]) / sum(v)) ^ 2) / sum(v))
    slope <- colSums(v * dnorm(y[these] , t , s * sum(v) ^ -0.2) * jump[these , , drop = FALSE]) / N
    # and the gaps that grow
    if (g > 0) {
      growth <- sum((w * h[, 1] * D[, j] * share[j] * g * (1 - y / t) ^ (g - 1) * y / t ^ 2)[these]) / N
      slope[c(3 , 3 + j)] <- slope[c(3 , 3 + j)] + growth
    }
    lin <- lin + outer(dims[[j]]$dt , slope)
  }
  ratio <- function(a , b) (lin[, a] - means[a] / means[b] * lin[, b]) / means[b]
  parts <- 3 + seq_along(dims)
  list(
    measures = list(value = unname(c(means[1] , means[2] / means[1] , means[3])) , lin = unname(cbind(lin[, 1] , ratio(2 , 1) , lin[, 3]))) ,
    contributions = list(value = unname(means[parts] / means[3]) , lin = unname(vapply(parts , function(a) ratio(a , 3) , numeric(length(w)))))
  )
}

# 60% of the median or of the mean of the people with a known value, and its linearized variable
line_by_hand <- function(y , w , type) {
  w[is.na(y)] <- 0
  y[is.na(y)] <- 0
  N <- sum(w)
  mean <- sum(w * y) / N
  if (type == "relm") return(list(t = 0.6 * mean , dt = 0.6 * (w != 0) * (y - mean) / N))
  o <- order(y)
  q <- y[o][which(cumsum(w[o]) / N >= 0.5)[1]]
  h <- sqrt(sum(w * (y - mean) ^ 2) / N) * N ^ -0.2
  list(t = 0.6 * q , dt = -0.6 * (w != 0) * ((y <= q) - 0.5) / sum(w * dnorm(y , q , h)))
}
