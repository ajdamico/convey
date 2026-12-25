#' At-risk-of-poverty rate
#'
#' Estimate the proportion of persons with income below the at-risk-of-poverty threshold.
#'
#' @param formula a formula specifying the income variable
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param quantiles income quantile, usually .50 (median)
#' @param percent fraction of the quantile, usually .60
#' @param na.rm Should cases with missing values be dropped?
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation has no effect on the estimate.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.replicates Return the replicate estimates?
#' @param ... arguments passed on to `svyarpt`
#'
#' @details you must run the \code{\link{convey_prep}} function on your survey design object immediately after creating it with the \code{svydesign} or \code{svrepdesign} function or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration.
#'
#' @return Object of class "\code{cvystat}", which are vectors with a "\code{var}" attribute giving the variance and a "\code{statistic}" attribute giving the name of the statistic.
#'
#' @author Djalma Pessoa and Anthony Damico
#'
#' @seealso \code{\link{svyarpt}}
#'
#' @references Guillaume Osier (2009). Variance estimation for complex indicators
#' of poverty and inequality. \emph{Journal of the European Survey Research
#' Association}, Vol.3, No.3, pp. 167-195,
#' ISSN 1864-3361, URL \url{https://ojs.ub.uni-konstanz.de/srm/article/view/369}.
#'
#' Jean-Claude Deville (1999). Variance estimation for complex statistics and estimators:
#' linearization and residual techniques. Survey Methodology, 25, 193-203,
#' URL \url{https://www150.statcan.gc.ca/n1/en/catalogue/12-001-X19990024882}.
#'
#' @keywords survey
#'
#' @examples
#'
#' library(survey)
#' library(laeken)
#' data(eusilc) ; names( eusilc ) <- tolower( names( eusilc ) )
#'
#' # linearized design
#' des_eusilc <- svydesign( ids = ~rb030 , strata = ~db040 ,  weights = ~rb050 , data = eusilc )
#' des_eusilc <- convey_prep( des_eusilc )
#'
#' svyarpr( ~eqincome , design = des_eusilc )
#'
#' # replicate-weighted design
#' des_eusilc_rep <- as.svrepdesign( des_eusilc , type = "bootstrap" )
#' des_eusilc_rep <- convey_prep( des_eusilc_rep )
#'
#' svyarpr( ~eqincome , design = des_eusilc_rep )
#'
#' \dontrun{
#'
#' # linearized design using a variable with missings
#' svyarpr( ~ py010n , design = des_eusilc )
#' svyarpr( ~ py010n , design = des_eusilc , na.rm = TRUE )
#' # replicate-weighted design using a variable with missings
#' svyarpr( ~ py010n , design = des_eusilc_rep )
#' svyarpr( ~ py010n , design = des_eusilc_rep , na.rm = TRUE )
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
#' svyarpr( ~ eqincome , design = dbd_eusilc )
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @export
svyarpr <- function(formula, design, ...) {
  check_one_variable(formula)
  UseMethod("svyarpr", design)
}

#' @rdname svyarpr
#' @export
svyarpr.survey.design <-
  function(formula,
           design,
           quantiles = 0.5,
           percent = 0.6,
           na.rm = FALSE,
           linearized = FALSE,
           influence = FALSE,
           ...) {
    # check the design
    check_design(design)
    check_srvyr(design)

    # collect income data
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]

    # collect weights of the domain and of the full sample
    w <- as.vector(weights(design , "sampling"))
    wf <- design$full_weights

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) {
      w[is.na(incvar)] <- 0
      wf[is.na(incvar)] <- 0
    }
    incvar[wf == 0] <- 0

    # threshold, from the full sample
    arpt <-
      relative_threshold(incvar , wf , "relq" , NULL , percent , quantiles , design , ...)

    # rate in the domain, and its linearized variable
    arpr <- arpr_linearized(incvar , w , arpt)

    # point estimate
    estimate <- arpr$value

    # name of the estimate
    labels <- income_name(formula)

    # linearized variable
    lin <- as.matrix(arpr$lin)
    lin[wf == 0 , ] <- 0
    dimnames(lin) <- list(rownames(design$variables) , labels)

    # compute variance. it is missing if the estimate cannot be computed
    variance <- matrix(NA_real_ , 1 , 1 , dimnames = list(labels , labels))
    if (all(is.finite(lin * wf)) && !is.na(estimate))
      variance[] <-
        survey::svyrecvar(
          lin * wf ,
          design$cluster ,
          design$strata ,
          design$fpc ,
          postStrata = design$postStrata
        )
    variance[is.nan(variance)] <- NA

    # build result object
    rval <- as.vector(estimate)
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "arpr"
    class(rval) <- c("cvystat" , "svystat")
    attr(rval , "lin") <- drop(lin)
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * wf
    if (linearized || influence) attr(rval , "index") <- as.numeric(seq_along(w))

    rval
  }

#' @rdname svyarpr
#' @export
svyarpr.svyrep.design <-
  function(formula,
           design,
           quantiles = 0.5,
           percent = 0.6,
           na.rm = FALSE,
           return.replicates = FALSE,
           ...) {
    # check the design
    check_design(design)
    check_srvyr(design)

    # collect income data
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]

    # collect weights of the domain and of the full sample
    w <- as.vector(weights(design , "sampling"))
    wf <- design$full_weights

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) {
      w[is.na(incvar)] <- 0
      wf[is.na(incvar)] <- 0
    }
    incvar[wf == 0] <- 0

    # rows used by the replicates, which estimate the threshold in the full sample
    rows <- which(wf != 0)
    y <- incvar[rows]
    d <- w[rows] != 0

    # rate in the domain, with the threshold of the full sample
    qfun <- quantile_function(y)
    ComputeArpr <- function(wf) {
      thresh <- percent * qfun(wf , quantiles)
      sum((y[d] <= thresh) * wf[d]) / sum(wf[d])
    }

    # compute point estimate and replicates
    estimate <- ComputeArpr(wf[rows])
    qq <- replicate_estimates(design , wf , rows , ComputeArpr)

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

    # build result object
    rval <- as.vector(estimate)
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "arpr"
    class(rval) <- c("cvystat" , "svrepstat")

    # keep replicates
    if (return.replicates) {
      if (is.matrix(qq)) colnames(qq) <- labels
      attr(qq , "scale") <- design$scale
      attr(qq , "rscales") <- design$rscales
      attr(qq , "mse") <- design$mse
      rval <- list(mean = rval , replicates = qq)
      class(rval) <- c("cvystat" , "svrepstat")
    }

    rval
  }

#' @rdname svyarpr
#' @export
svyarpr.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svyarpr", design)
  }

# poverty rate of a domain and its linearized variable
arpr_linearized <- function(y , w , arpt) {
  d <- w != 0
  value <- sum((y[d] <= arpt$value) * w[d]) / sum(w)

  # The first term of the linearized variable is the one of the *domain* poverty
  # rate, assuming we know the poverty threshold, defined over the entire
  # population. The derivative of the *domain* poverty rate wrt the *full sample*
  # estimated threshold then "propagates" the uncertainty of the threshold.
  #
  # This highlights three issues:
  #   1. The domain indicator should be used only for the domain poverty rate term,
  #      as observations outside the domain still influence the ARPT estimation.
  #   2. The derivative should be computed on the domain sample, since we are
  #      interested in the impact on the domain poverty rate;
  #   3. It is the derivative wrt to the estimated threshold, not the
  #      estimated quantile.
  #
  # The issue on (3) is the reason why convey differs from vardpoor here, which
  # computes the density on the quantile (differs from Osier 2009).
  lin <-
    threshold_mean_linearized(
      y ,
      w ,
      value ,
      arpt ,
      h = function(y , thresh) 1 * (y <= thresh) ,
      dh = function(y , thresh) 0 ,
      jump = 1
    )

  list(value = value , lin = lin)
}
