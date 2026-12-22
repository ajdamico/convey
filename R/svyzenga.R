#' Zenga index
#'
#' Estimate the Zenga index, a measure of inequality
#'
#' @param formula a formula specifying the income variable
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param na.rm Should cases with missing values be dropped?
#' @param deff Return the design effect (see \code{survey::svymean})
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation is outside the domain.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.replicates Return the replicate estimates?
#' @param ... future expansion
#'
#' @details you must run the \code{\link{convey_prep}} function on your survey design object immediately after creating it with the \code{svydesign} or \code{svrepdesign} function or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration.
#'
#' @return Object of class "\code{cvystat}", which are vectors with a "\code{var}" attribute giving the variance and a "\code{statistic}" attribute giving the name of the statistic.
#'
#' @author Djalma Pessoa, Guilherme Jacob, and Anthony Damico
#'
#' @seealso \code{\link{svygini}}
#'
#' @references Lucio Barabesi, Giancarlo Diana and Pier Francesco Perri (2016). Linearization of inequality indices in the design-based framework. Statistics, 50(5), 1161-1172.
#' DOI \doi{10.1080/02331888.2015.1135924}.
#'
#' Matti Langel and Yves Tille (2012). Inference by linearization for Zenga's new inequality index: a comparison with the Gini index.
#' Metrika, 75, 1093-1110. DOI \doi{10.1007/s00184-011-0369-1}.
#'
#' Matti Langel (2012). Measuring inequality in finite population sampling.
#' PhD thesis: Universite de Neuchatel,
#' URL \url{https://doc.rero.ch/record/29204/files/00002252.pdf}.
#'
#' @keywords survey
#'
#' @examples
#' library(survey)
#' library(laeken)
#' data(eusilc) ; names( eusilc ) <- tolower( names( eusilc ) )
#'
#' # linearized design
#' des_eusilc <- svydesign( ids = ~rb030 , strata = ~db040 ,  weights = ~rb050 , data = eusilc )
#' des_eusilc <- convey_prep(des_eusilc)
#'
#' svyzenga( ~eqincome , design = des_eusilc )
#'
#' # replicate-weighted design
#' des_eusilc_rep <- as.svrepdesign( des_eusilc , type = "bootstrap" )
#' des_eusilc_rep <- convey_prep(des_eusilc_rep)
#'
#' svyzenga( ~eqincome , design = des_eusilc_rep )
#'
#' \dontrun{
#'
#' # linearized design using a variable with missings
#' svyzenga( ~ py010n , design = des_eusilc )
#' svyzenga( ~ py010n , design = des_eusilc , na.rm = TRUE )
#' # replicate-weighted design using a variable with missings
#' svyzenga( ~ py010n , design = des_eusilc_rep )
#' svyzenga( ~ py010n , design = des_eusilc_rep , na.rm = TRUE )
#'
#' # database-backed design
#' library(RSQLite)
#' library(DBI)
#' dbfile <- tempfile()
#' conn <- dbConnect( RSQLite::SQLite() , dbfile )
#' dbWriteTable( conn , 'eusilc' , eusilc )
#'
#' dbd_eusilc <-
#' 	svydesign(
#' 		ids = ~rb030 ,
#' 		strata = ~db040 ,
#' 		weights = ~rb050 ,
#' 		data="eusilc",
#' 		dbname=dbfile,
#' 		dbtype="SQLite"
#' 	)
#'
#' dbd_eusilc <- convey_prep( dbd_eusilc )
#'
#' svyzenga( ~ eqincome , design = dbd_eusilc )
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @export
svyzenga <-
  function(formula, design, ...) {
    check_one_variable(formula)
    UseMethod("svyzenga", design)
  }

#' @rdname svyzenga
#' @export
svyzenga.survey.design <-
  function(formula ,
           design ,
           na.rm = FALSE ,
           deff = FALSE ,
           linearized = FALSE ,
           influence = FALSE ,
           ...) {
    # check the design
    check_design(design , prepared = FALSE)

    # collect income data
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]

    # collect weights of the domain
    w <- as.vector(weights(design , "sampling"))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) w[is.na(incvar)] <- 0
    incvar[w == 0] <- 0

    # check for negative incomes
    if (any(incvar[w != 0] < 0 , na.rm = TRUE))
      stop(
        "The Zenga index is defined for non-negative numeric variables only."
      )

    # point estimate
    estimate <- CalcZenga(incvar , w)

    # name of the estimate
    labels <- income_name(formula)

    # linearized variable
    lin <- as.matrix(CalcZenga_IF(incvar , w))
    lin[w == 0 , ] <- 0
    dimnames(lin) <- list(rownames(design$variables) , labels)

    # compute variance. it is missing if the estimate cannot be computed
    variance <- matrix(NA_real_ , 1 , 1 , dimnames = list(labels , labels))
    if (all(is.finite(lin * w)) && !is.na(estimate))
      variance[] <-
        survey::svyrecvar(
          lin * w ,
          design$cluster ,
          design$strata ,
          design$fpc ,
          postStrata = design$postStrata
        )
    variance[is.nan(variance)] <- NA

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , w , replace = identical(deff , "replace"))

    # build result object
    rval <- as.vector(estimate)
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "zenga"
    class(rval) <- c("cvystat" , "svystat")
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * w
    if (linearized || influence)
      attr(rval , "index") <-
        if (is.null(design$full_weights)) as.numeric(rownames(design$variables))
        else as.numeric(seq_along(w))
    if (is.character(deff) || deff) attr(rval , "deff") <- deff.estimate

    rval
  }

#' @rdname svyzenga
#' @export
svyzenga.svyrep.design <-
  function(formula ,
           design ,
           na.rm = FALSE ,
           deff = FALSE ,
           linearized = FALSE ,
           return.replicates = FALSE ,
           ...) {
    # check the design
    check_design(design , prepared = FALSE)

    # collect income data
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]

    # collect weights of the domain
    w <- as.vector(weights(design , "sampling"))

    # treat missing values: rows with a weight of zero do not count
    missings <- na.rm & is.na(incvar)
    w[missings] <- 0

    # rows used by the replicates. without convey_prep, a row can have replicate
    # weights and a sampling weight of zero
    rows <- if (is.null(design$full_weights)) which(!missings) else which(w != 0)
    rows <- rows[order(incvar[rows])]
    y <- incvar[rows]
    incvar[w == 0] <- 0

    # check for negative incomes
    if (any(incvar[w != 0] < 0 , na.rm = TRUE))
      stop(
        "The Zenga index is defined for non-negative numeric variables only."
      )

    # compute point estimate and replicates
    estimate <- CalcZenga(y , w[rows])
    qq <- replicate_estimates(design , w , rows , function(wi) CalcZenga(y , wi))

    # name of the estimate
    labels <- income_name(formula)

    # compute variance. it is missing if a replicate cannot be computed
    variance <- matrix(NA_real_ , 1 , 1 , dimnames = list(labels , labels))
    if (!anyNA(qq))
      variance[] <-
        survey::svrVar(
          qq ,
          design$scale ,
          design$rscales ,
          mse = design$mse ,
          coef = as.vector(estimate)
        )

    # linearized variable
    if (linearized || is.character(deff) || deff) {
      lin <- as.matrix(CalcZenga_IF(incvar , w))
      lin[w == 0 , ] <- 0
      dimnames(lin) <- list(rownames(design$variables) , labels)
    }

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , w , replace = identical(deff , "replace"))

    # build result object
    rval <- as.vector(estimate)
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "zenga"
    class(rval) <- c("cvystat" , "svrepstat")
    if (linearized) attr(rval , "linearized") <- lin
    if (linearized)
      attr(rval , "index") <-
        if (is.null(design$full_weights)) as.numeric(rownames(design$variables))
        else as.numeric(design$full_index)

    # keep replicates
    if (return.replicates) {
      if (is.matrix(qq)) colnames(qq) <- labels
      attr(qq , "scale") <- design$scale
      attr(qq , "rscales") <- design$rscales
      attr(qq , "mse") <- design$mse
      rval <- list(mean = rval , replicates = qq)
      class(rval) <- c("cvystat" , "svrepstat")
    }

    # add design effect estimate
    if (is.character(deff) || deff) attr(rval , "deff") <- deff.estimate

    rval
  }

#' @rdname svyzenga
#' @export
svyzenga.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svyzenga", design)
  }


# BDP2016 estimator
CalcZenga <- function(y.k , w.k) {
  # filter observation
  y.k <- y.k[w.k != 0]
  w.k <- w.k[w.k != 0]

  # reorder, unless the incomes are already sorted
  if (!isFALSE(is.unsorted(y.k))) {
    ordy <- order(y.k)
    y.k <- y.k[ordy]
    w.k <- w.k[ordy]
  }

  # compute intermediate statistical functionals
  N <- sum(w.k)
  Tot <- sum(w.k * y.k)
  Hy <- cumsum(w.k)
  Ky <- (Tot - cumsum(w.k * y.k)) + w.k * y.k

  # compute zenga
  1 - sum(w.k * (N - Hy) * (Tot - Ky) / (N * Hy * Ky))

}

# BDP2016 estimator
CalcZenga_IF <- function(y.k , w.k) {
  # treat null weights
  y.k <- ifelse(w.k == 0 , 0 , y.k)

  # reorder observations
  ordy <- order(y.k)
  y.k <- y.k[ordy]
  w.k <- w.k[ordy]

  # filter observations
  wf.k <- w.k
  y.k <- y.k[wf.k != 0]
  w.k <- wf.k[wf.k != 0]

  # compute intermediate statistical functionals
  N <- sum(w.k)
  Tot <- sum(w.k * y.k)
  Hy <- cumsum(w.k)
  Ky <- (Tot - cumsum(w.k * y.k)) + w.k * y.k

  # compute linearized variable
  T1 <- -(N - Hy) * (Tot - Ky) / (N * Hy * Ky)
  T2 <- -sum(w.k * (Tot - Ky) / Ky) / N ^ 2
  T3 <- -(y.k / N) * sum(w.k * (N - Hy) / (Hy * Ky))
  T4 <-
    sum(w.k * (Tot - Ky) / (Hy ^ 2 * Ky)) - cumsum(w.k * (Tot - Ky) / (Hy ^
                                                                         2 * Ky)) + (w.k * (Tot - Ky) / (Hy ^ 2 * Ky))
  T5 <- (Tot * y.k / N) * cumsum(w.k * (N - Hy) / (Hy * Ky ^ 2))
  lin.domain <- rowSums(cbind(T1 , T2 , T3 , T4 , T5))

  # return linearized variable
  lin <- rep(0 , length(wf.k))
  lin[wf.k != 0] <- lin.domain
  lin[ordy] <- lin
  lin

}
