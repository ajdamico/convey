# internal functions shared by the estimators.
#
# all of them follow the same rule: a design always has the rows of the full
# sample, and a domain is the set of rows with weights different from zero.
# rows with zero weights never enter a sum, and their linearized variables are zero.


### data ----------------------------------------------------------------------

# stop if the design cannot be used
check_design <- function(design , prepared = TRUE , full = FALSE) {

  is.rep <- inherits(design , "svyrep.design")

  if (is.null(design$full_weights)) {
    if (prepared || is.data.frame(design$pweights))
      stop(
        "you must run the ?convey_prep function on your survey design object immediately after creating it with the ",
        if (is.rep) "svrepdesign()" else "svydesign()" ,
        " function or, if its weights are calibrated, immediately after the calibration."
      )
    return(invisible(TRUE))
  }

  w <- weights(design , "sampling")
  fw <- design$full_weights
  if (is.rep) fw <- fw[design$full_index]

  if (length(w) != length(fw))
    stop(
      "the rows of the survey design object were changed after running the ?convey_prep function. use subset() on the object returned by convey_prep() to select a domain."
    )

  # a subset sets weights to zero, but never changes the other weights
  # and convey_prep never leaves combined replicate weights
  if (any(w != 0 & w != fw) || (is.rep && design$combined.weights))
    stop(
      "the weights of the survey design object were changed after running the ?convey_prep function. if the weights are calibrated, run convey_prep() after the calibration."
    )

  if (full && length(fw) != length(design$full_weights))
    stop(
      "this measure needs the full sample, but the domain was selected with `[`, which drops rows from replicate-weighted designs. use subset() or svyby() to select the domain."
    )

  invisible(TRUE)
}


# groups of a decomposition, as a matrix with one indicator per group.
# groups without observations in the domain are left out.
group_indicators <- function(group , w) {
  if (inherits(group , "labelled"))
    stop("This function does not support 'labelled' variables. Try factor().")
  group <- interaction(group)
  group[w == 0] <- NA
  group <- droplevels(group)
  ind <- sapply(levels(group) , function(z) 1 * (group == z))
  ind <- matrix(ind , nrow = length(w) , dimnames = list(NULL , levels(group)))
  ind[w == 0 , ] <- 0
  ind
}


### quantiles, densities and relative thresholds ------------------------------

# arguments in `...` are passed on to survey::oldsvyquantile
domain_quantile <- function(y , w , design , p , ...) {
  dots <- list(...)
  dots <- dots[names(dots) %in% names(formals(utils::getS3method("oldsvyquantile" , "survey.design" , envir = asNamespace("survey"))))]
  dots <- dots[!(names(dots) %in% c("x" , "design" , "quantiles" , "method" , "na.rm"))]
  if (length(dots) == 0) return(as.vector(computeQuantiles(y , w , p)))

  design$prob <- 1 / w
  class(design) <- setdiff(class(design) , c("convey.design" , "DBIsvydesign"))
  as.vector(do.call(
    survey::oldsvyquantile ,
    c(list(
      x = data.frame(y = y) ,
      design = design ,
      quantiles = p ,
      method = "constant"
    ) , dots)
  ))
}


# quantiles of one variable for many sets of weights: sorts the values only once,
# and gives the same results as computeQuantiles
quantile_function <- function(y) {
  ord <- order(y)
  y.sorted <- y[ord]
  missings <- is.na(y)
  any.missing <- any(missings)

  function(w , p) {
    if (any.missing && any(w[missings] != 0)) return(NA * p)
    total <- sum(w)
    if (total == 0) return(NA)
    if (any(w < 0) || any(p <= 0)) return(computeQuantiles(y , w , p))
    cdf <- cumsum(w[ord]) / total
    k <- vapply(p , function(this.p) sum(cdf < this.p) + 1 , numeric(1))
    # the last value of the cdf can be slightly smaller than one
    k <- pmin(k , max(which(w[ord] != 0)))
    y.sorted[k]
  }
}


# kernel estimate of the density of y at x ("F"), or of its product by y ("big_s")
kernel_density <- function(y , w , x , h = NULL , FUN = "F") {
  y <- y[w != 0]
  w <- w[w != 0]
  N <- sum(w)
  if (is.null(h)) h <- h_fun(y , w)
  vectf <- exp(-(((x - y) / h) ^ 2) / 2) / sqrt(2 * pi)
  if (FUN == "F") sum(vectf * w) / (N * h) else sum(vectf * w * y) / h
}


# linearized variable of a quantile
quantile_linearized <- function(y , w , p , q , density = kernel_density(y , w , q)) {
  ifelse(w != 0 , -(1 / (sum(w) * density)) * ((y <= q) - p) , 0)
}


# threshold estimated from the full sample, and its linearized variable
relative_threshold <-
  function(y ,
           wf ,
           type_thresh ,
           abs_thresh ,
           percent ,
           quantiles ,
           design ,
           ...) {

    if (type_thresh == "relq") {
      q <- domain_quantile(y , wf , design , quantiles , ...)
      value <- percent * q
      lin <- percent * quantile_linearized(y , wf , quantiles , q)
    } else if (type_thresh == "relm") {
      N <- sum(wf)
      mu <- sum(wf * y) / N
      value <- percent * mu
      lin <- ifelse(wf != 0 , percent * (y - mu) / N , 0)
    } else {
      value <- abs_thresh
      lin <- rep(0 , length(y))
    }

    list(value = value , lin = lin)
  }


# linearized variable of a mean of h( y , threshold ) in a domain, where dh is
# the derivative of h with respect to the threshold.
#
# `jump` is the change in h of a person that a small increase in the threshold
# brings across it: 1 if the person starts to count, such as in the poverty rate,
# -1 if the person no longer counts, and 0 if h is continuous at the threshold.
threshold_mean_linearized <-
  function(y , w , estimate , threshold , h , dh , jump = 0) {
    d <- w != 0
    N <- sum(w)
    th <- threshold$value

    lin <- rep(0 , length(y))
    lin[d] <- (h(y[d] , rows_of(th , d)) - estimate) / N

    if (any(threshold$lin != 0 , na.rm = TRUE) || anyNA(threshold$lin)) {
      slope <-
        sum(w[d] * dh(y[d] , th)) / N +
        (if (jump == 0) 0 else jump * kernel_density(y , w , th))
      lin <- lin + slope * threshold$lin
    }
    lin
  }


# values of the selected rows, for objects that have one value or one per row
rows_of <- function(x , rows) if (length(x) == 1) x else x[rows]

# weighted total of x. rows with zero weight do not count, even if x is missing or
# infinite.
weighted_total <- function(x , w) {
  total <- sum(w * x)
  if (is.na(total)) sum((w * x)[w != 0]) else total
}


### replicates ----------------------------------------------------------------

# apply FUN to each set of replicate weights of the selected rows, in the order of
# `rows`. returns a vector, or a matrix with one row per replicate.
replicate_estimates <- function(design , w , rows , FUN) {
  rw <- design$repweights
  # compressed weights keep each distinct row once
  if (inherits(rw , "repweights_compressed")) {
    index <- rw$index[rows]
    rw <- rw$weights
  } else {
    index <- rows
    rw <- as.matrix(rw)
  }
  w <- if (design$combined.weights) rep(1 , length(rows)) else w[rows]
  qq <- sapply(seq_len(ncol(rw)) , function(b) FUN(as.vector(rw[index , b]) * w))
  if (is.matrix(qq)) t(qq) else as.vector(qq)
}


### functions of each measure ----------------------------------------------------

# the functions that compute a measure have the same names and arguments:
#   Calc<measure>(y , w , ...): the estimate
#   Calc<measure>_IF(y , w , ...): the linearized variable, with one value for each
#     row, in the order of the rows, and zero in the rows with zero weight
#   Calc<measure>_Score(y , ...): the part of each income in the measure, which does
#     not depend on the weights. the measures based on ranks do not have one.
# y are the incomes, w the weights, and `...` the parameters of the measure, in the
# order of the arguments of the svy function. rows with zero weight do not count,
# even if the income is missing.


### variances -------------------------------------------------------------------

# variance under simple random sampling of the total of the linearized variables
srs_variance <- function(lin , w , dropped = NULL , replace = FALSE) {
  lin <- as.matrix(lin)
  n <- sum(w != 0) + sum(dropped != 0)
  N <- sum(w) + sum(dropped)
  center <- colSums(lin * w) / N
  # the linearized variables of the dropped rows are zero
  dev <- sweep(lin , 2 , center)
  s2 <- (crossprod(dev * w , dev) + sum(dropped) * tcrossprod(center)) / N * n / (n - 1)
  vsrs <- s2 * N ^ 2 / n
  if (n < 2) vsrs[] <- NA
  if (replace) vsrs else vsrs * (N - n) / N
}


# label of the estimate
income_name <- function(formula) strsplit(as.character(formula)[[2]] , ' \\+ ')[[1]]


### arguments -----------------------------------------------------------------

check_one_variable <- function(x , argument = "formula") {
  if (length(attr(terms.formula(x) , "term.labels")) > 1)
    stop(
      "convey package functions currently only support one variable in the `" ,
      argument ,
      "=` argument" ,
      call. = FALSE
    )
}


### measures that depend on a threshold ---------------------------------------

# thresholds given by the user: one value, or one value for each row of the design,
# as a vector or as a formula with a variable of the design. NULL if the threshold
# is relative.
absolute_threshold <- function(type_thresh , abs_thresh , design) {
  if (type_thresh != "abs") return(NULL)
  if (is.null(abs_thresh))
    stop("abs_thresh= must be specified when type_thresh='abs'")

  if (inherits(abs_thresh , "formula")) {
    check_one_variable(abs_thresh , "abs_thresh")
    abs_thresh <-
      model.frame(abs_thresh , design$variables , na.action = na.pass)[[1]]
  }

  if (!is.numeric(abs_thresh) && !all(is.na(abs_thresh)))
    stop("abs_thresh= must be numeric, or a formula with a numeric variable of the design.")
  if (!(length(abs_thresh) %in% c(1 , nrow(design$variables))))
    stop(
      "abs_thresh= must have one value, or one value for each row of the design. for thresholds that vary by row, use a formula with a variable of the design, such as abs_thresh = ~ z."
    )
  as.vector(abs_thresh)
}


# estimate, threshold and replicates of a measure of the domain, where the
# threshold comes from the full sample. FUN( y , w , thresh ) computes the
# measure with the incomes and the weights of the domain.
replicate_threshold_measure <-
  function(incvar ,
           w ,
           wf ,
           design ,
           type_thresh ,
           abs_thresh ,
           percent ,
           quantiles ,
           FUN) {

    # absolute thresholds only need the rows of the domain
    if (type_thresh == "abs") {
      rows <- which(w != 0)
      y <- incvar[rows]
      th <- rows_of(abs_thresh , rows)
      return(list(
        estimate = FUN(y , w[rows] , th) ,
        replicates = replicate_estimates(design , w , rows , function(wi) FUN(y , wi , th)) ,
        thresh = abs_thresh
      ))
    }

    rows <- which(wf != 0)
    y <- incvar[rows]
    d <- which(w[rows] != 0)
    y.domain <- y[d]
    if (type_thresh == "relq") qfun <- quantile_function(y)
    thresh_function <- function(wi)
      percent * (if (type_thresh == "relq") qfun(wi , quantiles) else sum(y * wi) / sum(wi))
    thresh <- thresh_function(wf[rows])

    list(
      estimate = FUN(y.domain , w[rows][d] , thresh) ,
      replicates = replicate_estimates(design , wf , rows , function(wi)
        FUN(y.domain , wi[d] , thresh_function(wi))) ,
      thresh = thresh
    )
  }
