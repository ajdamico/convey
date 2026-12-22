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
    if ((prepared && is.null(attr(design , "full_design"))) || is.data.frame(design$pweights))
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


### replicates ----------------------------------------------------------------

# apply FUN to each set of replicate weights of the selected rows. returns a
# vector, or a matrix with one row per replicate.
replicate_estimates <- function(design , w , rows , FUN) {
  rw <- design$repweights
  if (length(rows) < length(w)) rw <- rw[rows , , drop = FALSE]
  rw <- as.matrix(rw)
  w <- if (design$combined.weights) rep(1 , length(rows)) else w[rows]
  qq <- sapply(seq_len(ncol(rw)) , function(b) FUN(as.vector(rw[, b]) * w))
  if (is.matrix(qq)) t(qq) else as.vector(qq)
}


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
