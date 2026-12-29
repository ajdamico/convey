# internal functions shared by the estimators.
#
# all of them follow the same rule: a design always has the rows of the full
# sample, and a domain is the set of rows with weights different from zero.
# rows with zero weights never enter a sum, and their linearized variables are zero.


### data ----------------------------------------------------------------------

# stop if the design cannot be used. only the measures that estimate a threshold from
# the full sample need convey_prep. `reason` says why, in the error.
check_design <- function(design , prepared = FALSE ,
                         reason = "this measure uses a threshold estimated from the full sample, and a survey design object does not tell whether its rows are the full sample or only a domain. ") {

  check_phases(design)

  is.rep <- inherits(design , "svyrep.design")

  if (is.null(design$full_weights)) {
    if (is.rep && !is.data.frame(design$pweights)) check_weights(design)
    if (prepared || is.data.frame(design$pweights))
      stop(
        if (prepared)
          reason
        else
          "the weights of this design are stored as a data frame, which only convey_prep() converts. " ,
        "you must run the ?convey_prep function on your survey design object immediately after creating it with the ",
        if (is.rep) "svrepdesign()" else "svydesign()" ,
        " function or, if its weights are calibrated, immediately after the calibration."
      )
    return(invisible(TRUE))
  }

  w <- weights(design , "sampling")
  fw <- design$full_weights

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

  invisible(TRUE)
}


# the designs with more than one phase have other components, which are not read here
check_phases <- function(design) {
  if (inherits(design , c("twophase" , "twophase2" , "multiphase")))
    stop("designs with two or more phases are not supported by the convey package.")
}


# weights of the full sample, for the rows of the design. a design without convey_prep
# only has its own weights, which is all that absolute thresholds need.
# svrepdesign() accepts missing weights. if they are given as a formula, it leaves these rows
# out of the weights, but not out of the data, so the other weights go to the wrong people.
# the variables of database-backed designs may not have been read yet.
check_weights <- function(design) {
  w <- weights(design , "sampling")
  rows <- nrow(design$variables)
  if (anyNA(w) || (length(rows) == 1 && rows > 0 && length(w) != rows))
    stop(
      "some weights of the survey design object are missing, or are not the ones of its rows. remove the rows without a weight from the data and from the replicate weights before using the svrepdesign() function." ,
      call. = FALSE
    )
}

full_sample_weights <- function(design) {
  if (is.null(design$full_weights)) return(as.vector(weights(design , "sampling")))
  design$full_weights
}


# positions of the rows of a design without convey_prep in the data that it was created
# with, which are their names. rows with other names have their positions in the design.
row_numbers <- function(variables) {
  numbers <- suppressWarnings(as.numeric(rownames(variables)))
  if (anyNA(numbers)) as.numeric(seq_along(numbers)) else numbers
}


# groups of a decomposition, as a matrix with one indicator per group.
# groups without observations in the domain are left out.
group_indicators <- function(group , w) {
  if (inherits(group , "labelled"))
    stop("This function does not support 'labelled' variables. Try factor().")
  group <- interaction(group)
  group[w == 0] <- NA
  group <- droplevels(group)
  ind <- vapply(levels(group) , function(z) 1 * (group == z) , numeric(length(group)))
  ind <- matrix(ind , nrow = length(w) , dimnames = list(NULL , levels(group)))
  ind[w == 0 , ] <- 0
  ind
}


# the arguments of `...` in a generic function, where the ones given by position do not have a
# name. arguments are the ones that follow the design in the methods, in their order.
name_arguments <- function(dots , arguments) {
  if (length(dots) == 0) return(dots)
  given <- names(dots)
  if (is.null(given)) given <- rep("" , length(dots))
  unnamed <- which(given == "")
  free <- setdiff(arguments , given)
  n <- min(length(unnamed) , length(free))
  given[unnamed[seq_len(n)]] <- free[seq_len(n)]
  stats::setNames(dots , given)
}

### quantiles, densities and relative thresholds ------------------------------

# arguments in `...` are passed on to survey::oldsvyquantile, except method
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


# kernel estimate of the density of y at x ("F"), or of its product by y ("big_s").
# h is the bandwidth, or the rule that computes it from y and w (see h_fun).
kernel_density <- function(y , w , x , h = "N" , FUN = "F") {
  y <- y[w != 0]
  w <- w[w != 0]
  N <- sum(w)
  if (!is.numeric(h)) h <- h_fun(y , w , h)
  vectf <- exp(-(((x - y) / h) ^ 2) / 2) / sqrt(2 * pi)
  if (FUN == "F") sum(vectf * w) / (N * h) else sum(vectf * w * y) / h
}


# linearized variable of a quantile
quantile_linearized <- function(y , w , p , q , bandwidth = "N" ,
                                density = kernel_density(y , w , q , bandwidth)) {
  ifelse(w != 0 , -(1 / (sum(w) * density)) * ((y <= q) - p) , 0)
}


# threshold relative to a quantile or a mean. `percent * center` can be a little smaller or
# larger than the number that it represents: 0.7 * 23000 is below 16100, and 0.55 * 100 is
# above 55. the people with an income equal
# to the threshold would be on the wrong side of it, so the product is rounded to 14 digits.
# if the center has more digits than that, no income is expected to be equal to the
# threshold, except with percent = 1, and the product is not rounded.
relative_line <- function(percent , center) {
  line <- percent * center
  if (isTRUE(all(signif(center , 14) == center))) signif(line , 14) else line
}

# mean of the incomes. if it is a number with few digits, except for the error of the sums,
# which can be above or below it, it is that number
center_mean <- function(y , w) {
  mu <- sum(w * y) / sum(w)
  rounded <- signif(mu , 12)
  if (isTRUE(abs(mu - rounded) <= 1e-14 * abs(mu))) rounded else mu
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
           bandwidth = "N" ,
           ...) {

    if (type_thresh == "relq") {
      q <- domain_quantile(y , wf , design , quantiles , ...)
      value <- relative_line(percent , q)
      lin <- percent * quantile_linearized(y , wf , quantiles , q , bandwidth)
    } else if (type_thresh == "relm") {
      N <- sum(wf)
      mu <- sum(wf * y) / N
      value <- relative_line(percent , center_mean(y , wf))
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
  function(y , w , estimate , threshold , h , dh , jump = 0 , bandwidth = "N") {
    d <- w != 0
    N <- sum(w)
    th <- threshold$value

    lin <- rep(0 , length(y))
    lin[d] <- (h(y[d] , rows_of(th , d)) - estimate) / N

    if (any(threshold$lin != 0 , na.rm = TRUE) || anyNA(threshold$lin)) {
      slope <-
        sum(w[d] * dh(y[d] , th)) / N +
        (if (jump == 0) 0 else jump * kernel_density(y , w , th , bandwidth))
      lin <- lin + slope * threshold$lin
    }
    lin
  }


# people with incomes at the threshold count as poor, unless `strict`
is_poor <- function(y , thresh , strict = FALSE) if (strict) y < thresh else y <= thresh

# values of the selected rows, for objects that have one value or one per row
rows_of <- function(x , rows) if (length(x) == 1) x else x[rows]

# weighted total of x. rows with zero weight do not count, even if x is missing or
# infinite.
weighted_total <- function(x , w) {
  total <- sum(w * x)
  if (is.na(total)) sum((w * x)[w != 0]) else total
}


### replicates ----------------------------------------------------------------

# rows used by the estimate or by a replicate, in the shape of w. convey_prep gives replicate
# weights of zero to the rows with a sampling weight of zero. in a design without it, these
# rows can have replicate weights, and the replicates use them, as in the survey package.
replicate_rows <- function(design , w , missings = FALSE) {
  used <- w != 0
  if (is.null(design$full_weights) && design$combined.weights && !all(used | missings)) {
    weighted <- rowSums(unclass(as.matrix(design$repweights)) != 0) > 0
    used <- used | (!missings & weighted)
  }
  used
}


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

# variance of the totals of the linearized variables. x has them multiplied by the weights,
# with one row for each row of the design.
linearized_variance <- function(x , design) {
  x <- as.matrix(x)
  class(design) <- setdiff(class(design) , "convey.domains")

  # svyrecvar() does not read the joint probabilities of these designs, and svytotal() does.
  # it multiplies the variable by the weights.
  if (inherits(design , "pps")) {
    w <- full_sample_weights(design)
    class(design) <- setdiff(class(design) , c("convey.design" , "DBIsvydesign"))
    design$prob <- 1 / w
    z <- x / w
    z[w == 0 ,] <- 0
    return(unname(as.matrix(stats::vcov(survey::svytotal(z , design)))))
  }

  # if the estimates depend only on people in the domain, the variance is the one of the
  # domain in the survey package. it is equal to the one with all the rows, except if a
  # stratum has only one cluster, in the design or in the domain.
  outside <- design$outside
  if (any(outside) && isTRUE(all(x[outside ,] == 0))) {
    domain <- design
    domain$variables <- NULL
    # some designs give a warning about strata with one cluster in the domain
    domain <- suppressWarnings(domain[, , drop = TRUE])
    # and keep all the rows, such as the ones with calibrated weights
    if (nrow(domain$cluster) < nrow(x)) x <- x[!outside , , drop = FALSE]
    design <- domain
  }

  survey::svyrecvar(x , design$cluster , design$strata , design$fpc , postStrata = design$postStrata)
}


# variance under simple random sampling of the total of the linearized variables. if
# w has one column for each variable, the variables can have missing values in
# different rows, and only the variances are computed, not the covariances.
srs_variance <- function(lin , w , replace = FALSE) {
  lin <- as.matrix(lin)
  if (is.matrix(w) && ncol(w) > 1) {
    vsrs <- matrix(NA_real_ , ncol(w) , ncol(w))
    for (v in seq_len(ncol(w)))
      vsrs[v , v] <- srs_variance(lin[, v] , w[, v] , replace)
    return(vsrs)
  }
  w <- as.vector(w)
  n <- sum(w != 0)
  N <- sum(w)
  center <- colSums(lin * w) / N
  dev <- sweep(lin , 2 , center)
  s2 <- crossprod(dev * w , dev) / N * n / (n - 1)
  vsrs <- s2 * N ^ 2 / n
  if (n < 2) vsrs[] <- NA
  # as svymean() of the survey package
  if (!replace && isTRUE(N < n)) {
    warning("the design effect is missing, because the sample is larger than the estimated population: are weights correctly scaled?")
    vsrs[] <- NA
  }
  if (replace) vsrs else vsrs * (N - n) / N
}


# linearized variables in the scale that the user asks for:
#   "linearized": z , the linearized variable of Deville (1999)
#   "influence": w z , the contribution of each row to the estimated total of z
#   "hampel": N z , the influence function of Hampel (1974)
#   "rif": estimate + N z , the recentered influence function
# w has the weights of the domain and wf the ones of the full sample, which differ only
# in measures with a threshold. N and the estimate are the ones of the domain. rows of
# the domain that are not used because of missing values get a missing value in the last
# two, so that a regression does not take them as zeros.
# the influence function of a total takes N as known: N z - total.
scale_linearized <- function(lin , w , estimate , return.if , design , wf = w , total = FALSE) {
  if (return.if == "linearized") return(lin)
  if (return.if == "influence") return(lin * wf)
  # one column for each estimate, also when all of them use the same rows
  w <- matrix(w , nrow(lin) , ncol(lin))
  scaled <- sweep(lin , 2 , colSums(w) , "*")
  if (total) scaled <- scaled - sweep(w != 0 , 2 , estimate , "*")
  if (return.if == "rif") scaled <- scaled + sweep(w != 0 , 2 , estimate , "*")
  scaled[w == 0 & as.vector(weights(design , "sampling")) != 0] <- NA
  scaled
}


### names -----------------------------------------------------------------------

# name of each estimate: the variables of the formula
income_names <- function(formula) attr(terms.formula(formula) , "term.labels")

# values that come with the estimates, such as thresholds. they only need names if
# there are several variables.
name_values <- function(x , labels) if (length(labels) > 1) stats::setNames(x , labels) else x


### arguments -----------------------------------------------------------------

# a formula with variables of the design. the ones with a left side have a second variable,
# which model.frame() puts before the others.
check_one_sided <- function(x , argument) {
  if (inherits(x , "formula") && length(x) == 3)
    stop(argument , "= must be a formula without a left side, such as ~ y." , call. = FALSE)
}

# functions that accept several variables, such as ~ y1 + y2
check_variables <- function(formula) {
  check_one_sided(formula , "formula")
  tt <- terms.formula(formula)
  if (length(attr(tt , "term.labels")) == 0 || any(attr(tt , "order") > 1))
    stop(
      "formula= must have the names of one or more variables, such as ~ y or ~ y1 + y2." ,
      call. = FALSE
    )
}

# the groups can be crossed, such as in ~ region:sex
check_one_variable <- function(x , argument = "formula" , crossed = FALSE) {
  check_one_sided(x , argument)
  tt <- terms.formula(x)
  if (length(attr(tt , "term.labels")) > 1)
    stop(
      "this function accepts only one variable in the `" ,
      argument ,
      "=` argument. run it once for each variable." ,
      call. = FALSE
    )
  if (length(attr(tt , "term.labels")) == 0 || (!crossed && attr(tt , "order") > 1))
    stop(argument , "= must have the name of one variable, such as ~ y." , call. = FALSE)
}

# income data, with one column for each variable
income_data <- function(formula , design , argument = "formula") {
  x <- model.frame(formula , design$variables , na.action = na.pass)
  for (v in names(x)) {
    if (!is.null(dim(x[[v]])))
      stop(argument , "= must have variables with one column. `" , v , "` has more than one." , call. = FALSE)
    if (!is.numeric(x[[v]]) && !is.logical(x[[v]]))
      stop(argument , "= must have numeric variables. `" , v , "` is not numeric." , call. = FALSE)
  }
  as.matrix(x , rownames.force = FALSE)
}

# groups of a decomposition: one variable, or the combinations of the ones that are crossed
group_data <- function(subgroup , design) {
  x <- model.frame(subgroup , design$variables , na.action = na.pass)
  if (length(x) == 1) x[[1]] else interaction(x , drop = TRUE)
}

# arguments that must be one number
check_one_number <- function(x , argument) {
  if (!is.numeric(x) || length(x) != 1)
    stop(argument , "= must be one number." , call. = FALSE)
}

# order of a quantile
check_order <- function(x , argument) {
  if (!is.numeric(x) || length(x) != 1 || !isTRUE(x >= 0 && x <= 1))
    stop(argument , "= must be one number between 0 and 1, such as 0.2 for 20%." , call. = FALSE)
}

# arguments of the relative thresholds
check_relative <- function(percent , quantiles , type_thresh = "relq") {
  if (type_thresh == "abs") return(invisible(TRUE))
  if (!is.numeric(percent) || length(percent) != 1 || !isTRUE(percent > 0 && percent < Inf))
    stop("percent= must be one positive number, such as 0.6 for 60%." , call. = FALSE)
  if (type_thresh == "relq") check_order(quantiles , "quantiles")
}

# measures that divide by the threshold, or take its logarithm, only exist if it is
# positive. the other ones can be computed, but a relative threshold that is not positive
# is not what the user expects: 60% of a negative median is above the median.
check_threshold <- function(thresh , type_thresh , positive = FALSE) {
  if (!any(thresh <= 0 , na.rm = TRUE)) return(invisible(TRUE))
  if (positive)
    stop(
      if (type_thresh == "abs") "abs_thresh= has" else "the relative threshold is" ,
      if (type_thresh == "abs") " values that are zero or negative" else paste0(" " , format(thresh)) ,
      ", and this measure only exists for positive thresholds." ,
      call. = FALSE
    )
  if (type_thresh != "abs")
    warning(
      "the relative threshold is " , format(thresh) , ". with a threshold of zero or below, check if this measure makes sense for this variable." ,
      call. = FALSE
    )
}

# bandwidth of the densities: a rule or a number
check_bandwidth <- function(bandwidth , argument = "bandwidth") {
  if (length(bandwidth) != 1 ||
      !(bandwidth %in% c("N" , "n" , "robust") || (is.numeric(bandwidth) && is.finite(bandwidth) && bandwidth > 0)))
    stop(
      argument ,
      '= must be "N", "n", "robust" or a positive number, in the unit of the incomes. see ?h_fun for the rules.' ,
      call. = FALSE
    )
}

# warn about what was not matched with a published result: `strict`, or a bandwidth that
# is not one of the `matched` rules. `others` has the text of any other feature. there is one
# warning for each call.
warn_experimental <- function(strict = FALSE , bandwidth = "N" , matched = "N" , others = NULL) {
  features <-
    c(
      if (isTRUE(strict)) "strict = TRUE" ,
      if (!(bandwidth %in% matched))
        paste("bandwidth =" , if (is.character(bandwidth)) dQuote(bandwidth , FALSE) else bandwidth) ,
      others
    )
  if (length(features) > 0)
    warning(
      warningCondition(
        paste0(
          "this call uses experimental features, which were not matched with a published result: " ,
          paste(features , collapse = ", ") ,
          ". see the help page of the function."
        ) ,
        class = "convey_experimental"
      )
    )
}

# show each of these warnings only once, when a function is called many times
warn_experimental_once <- function(expr) {
  shown <- character(0)
  withCallingHandlers(
    expr ,
    convey_experimental = function(w) {
      if (conditionMessage(w) %in% shown) invokeRestart("muffleWarning")
      shown <<- c(shown , conditionMessage(w))
    }
  )
}


### measures that depend on a threshold ---------------------------------------

# thresholds given by the user: one value, or one value for each row of the design,
# as a vector or as a formula with a variable of the design. NULL if the threshold
# is relative.
absolute_threshold <- function(type_thresh , abs_thresh , design) {
  if (type_thresh != "abs") {
    check_srvyr(design)
    return(NULL)
  }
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
           used ,
           design ,
           type_thresh ,
           abs_thresh ,
           percent ,
           quantiles ,
           FUN ,
           positive = FALSE) {

    # absolute thresholds only need the rows of the domain
    if (type_thresh == "abs") {
      rows <- which(used & (w != 0 | wf == 0))
      y <- incvar[rows]
      th <- rows_of(abs_thresh , rows)
      check_threshold(th , type_thresh , positive)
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
      relative_line(percent , if (type_thresh == "relq") qfun(wi , quantiles) else center_mean(y , wi))
    thresh <- thresh_function(wf[rows])
    check_threshold(thresh , type_thresh , positive)
    # the measure does not exist in the replicates with a threshold that is not positive
    replicate_thresh <- function(wi) {
      value <- thresh_function(wi)
      if (positive && isTRUE(value <= 0)) NA_real_ else value
    }

    list(
      estimate = FUN(y.domain , w[rows][d] , thresh) ,
      replicates = replicate_estimates(design , wf , rows , function(wi)
        FUN(y.domain , wi[d] , replicate_thresh(wi))) ,
      thresh = thresh
    )
  }
