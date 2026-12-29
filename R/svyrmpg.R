

#' Relative median poverty gap
#'
#' Estimate the difference between the at-risk-of-poverty threshold (\code{arpt}) and the median income of the people with incomes up to it, relative to the \code{arpt}.
#'
#'
#' @param formula a formula specifying the income variable, or several, such as \code{~ y1 + y2} (see the section \emph{Several variables})
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param quantiles income quantile, usually .5 (median)
#' @param percent fraction of the quantile, usually .60
#' @param na.rm Should cases with missing values be dropped?
#' @param thresh return the poverty threshold
#' @param poor_median return the median income of poor people
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation has no effect on the estimate.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.if Which form of the linearized variable should be returned? \code{"none"}, \code{"linearized"}, \code{"influence"}, \code{"hampel"} (the influence function) or \code{"rif"} (the recentered influence function). See the section \emph{Linearized variables and influence functions}.
#' @param bandwidth bandwidth of the estimated densities: \code{"N"} (the default), \code{"n"} or \code{"robust"}, which are the rules of \code{\link{h_fun}}, or a positive number, in the unit of the incomes. The rule \code{"robust"} is meant for incomes with a heavy upper tail. Only the default was matched with published results; the other options are experimental, and give a warning. It changes the standard errors of linearized designs, not the estimates.
#' @param strict if \code{FALSE} (the default), people with incomes equal to the poverty threshold are poor. If \code{TRUE}, only the ones with incomes below it are. \code{strict = TRUE} is experimental, and gives a warning: it was not matched with a published result that depends on it.
#' @param return.replicates Return the replicate estimates?
#' @param ... future expansion
#'
#' @details the poverty threshold is estimated from the full sample, so you must run the \code{\link{convey_prep}} function on your survey design object immediately after creating it with the \code{svydesign} or \code{svrepdesign} function or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration.
#'
#' If all the poor people of the domain have incomes of zero, the gap is one and the standard error is missing in linearized designs, with a warning, because the density cannot be estimated where many people have the same income.
#'
#' The function stops if the threshold is zero or negative, because the measure divides by it.
#'
#' @section Formulas:
#' Let \eqn{\hat{t}} be the poverty threshold, estimated from the full sample, and \eqn{z_k^{t}} its linearized variable, both given in \code{\link{svyarpt}}. Let \eqn{\hat{m}} be the median income of the poor of the domain and \eqn{z_k^{m}} its linearized variable, both given in \code{\link{svypoormed}}. The estimator is
#' \deqn{\hat{\Gamma} = \frac{\hat{t} - \hat{m}}{\hat{t}}}
#' and its linearized variable is
#' \deqn{z_k = \frac{\hat{m}}{\hat{t}^2} z_k^{t} - \frac{1}{\hat{t}} z_k^{m}}
#'
#' People with incomes equal to the threshold are poor, unless \code{strict = TRUE}.
#'
#' @inheritSection linearized_variables Linearized variables and influence functions
#' @inheritSection linearized_variables Several variables
#' @inheritSection linearized_variables Incomes with many equal values
#'
#' @return Object of class \code{cvystat}, and also \code{svystat} or, in replicate-weighted designs, \code{svrepstat}: the estimates, with the attributes \code{var}, their variance or, if there are several, their covariance matrix, and \code{statistic}, the name of the measure. The functions \code{coef}, \code{SE}, \code{vcov} and \code{confint} work on it. With \code{return.replicates = TRUE}, the result of a replicate-weighted design is a list with this object, \code{mean}, and the estimates of the replicates, \code{replicates}.
#'
#' @author Djalma Pessoa and Anthony Damico
#'
#' @seealso \code{\link{svyarpt}}
#'
#' @references Guillaume Osier (2009). Variance estimation for complex indicators
#' of poverty and inequality using linearization techniques. \emph{Survey Research Methods}, Vol.3, No.3, pp. 167-195,
#' ISSN 1864-3361, URL \url{https://ojs.ub.uni-konstanz.de/srm/article/view/369}.
#'
#' Jean-Claude Deville (1999). Variance estimation for complex statistics and estimators:
#' linearization and residual techniques. Survey Methodology, 25, 193-203,
#' URL \url{https://www150.statcan.gc.ca/n1/en/catalogue/12-001-X19990024882}.
#'
#' @keywords survey
#'
#' @examplesIf requireNamespace("laeken", quietly = TRUE)
#'
#' library(survey)
#' library(laeken)
#' data(eusilc) ; names( eusilc ) <- tolower( names( eusilc ) )
#'
#' # linearized design
#' des_eusilc <- svydesign( ids = ~rb030 , strata = ~db040 ,  weights = ~rb050 , data = eusilc )
#' des_eusilc <- convey_prep( des_eusilc )
#'
#' svyrmpg( ~eqincome , design = des_eusilc, thresh = TRUE )
#'
#' # replicate-weighted design
#' des_eusilc_rep <- as.svrepdesign( des_eusilc , type = "bootstrap" )
#' des_eusilc_rep <- convey_prep( des_eusilc_rep )
#'
#' svyrmpg( ~eqincome , design = des_eusilc_rep, thresh = TRUE )
#'
#' \dontrun{
#'
#' # linearized design using a variable with missings
#' svyrmpg( ~ py010n , design = des_eusilc )
#' svyrmpg( ~ py010n , design = des_eusilc , na.rm = TRUE )
#' # replicate-weighted design using a variable with missings
#' svyrmpg( ~ py010n , design = des_eusilc_rep )
#' svyrmpg( ~ py010n , design = des_eusilc_rep , na.rm = TRUE )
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
#' svyrmpg( ~ eqincome , design = dbd_eusilc )
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @export
svyrmpg <-
  function(formula, design, ...) {
    check_variables(formula)
    UseMethod("svyrmpg", design)
  }

#' @rdname svyrmpg
#' @export
svyrmpg.survey.design <-
  function(formula ,
           design ,
           quantiles = 0.5 ,
           percent = 0.6 ,
           na.rm = FALSE ,
           thresh = FALSE ,
           poor_median = FALSE ,
           linearized = FALSE ,
           influence = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           bandwidth = "N" ,
           strict = FALSE ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_bandwidth(bandwidth)
    check_relative(percent , quantiles)
    check_design(design , prepared = TRUE)
    check_srvyr(design)
    warn_experimental(strict = strict , bandwidth = bandwidth)

    # collect income data, with one column for each variable
    incvar <- income_data(formula , design)

    # name of each estimate
    labels <- income_names(formula)

    # collect weights of the domain and of the full sample, with one column for each variable
    w <- matrix(weights(design , "sampling") , nrow(incvar) , length(labels))
    wf <- matrix(full_sample_weights(design) , nrow(incvar) , length(labels))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) {
      w[is.na(incvar)] <- 0
      wf[is.na(incvar)] <- 0
    }
    incvar[wf == 0] <- 0

    # point estimates and linearized variables
    estimate <- rep(NA_real_ , length(labels))
    lin <- matrix(0 , nrow(incvar) , length(labels) , dimnames = list(rownames(design$variables) , labels))
    # threshold and median income of the poor, one row for each variable
    parts <- matrix(NA_real_ , length(labels) , 2)
    for (v in seq_along(labels)) {
      # threshold, from the full sample
      arpt <-
        relative_threshold(incvar[, v] , wf[, v] , "relq" , NULL , percent , quantiles , design , bandwidth)
      check_threshold(arpt$value , "relq" , positive = TRUE)

      # median income of the poor of the domain
      medp <- poormed_linearized(incvar[, v] , w[, v] , arpt , design , labels[v] , strict , bandwidth)

      # linearize RMPG
      rmpg <-
        contrastinf(quote((ARPT - MEDP) / ARPT) , list(ARPT = arpt , MEDP = medp))
      estimate[v] <- if (is.nan(rmpg$value)) NA else rmpg$value
      parts[v , ] <- c(arpt$value , medp$value)
      lin[, v] <- rmpg$lin
    }
    lin[wf == 0] <- 0

    # compute variance. it is missing if the estimate cannot be computed
    valid <- colSums(!is.finite(lin * wf)) == 0 & !is.na(estimate)
    variance <- matrix(NA_real_ , length(labels) , length(labels) , dimnames = list(labels , labels))
    if (any(valid))
      variance[valid , valid] <-
        linearized_variance((lin * wf)[, valid , drop = FALSE] , design)
    variance[is.nan(variance)] <- NA

    # build result object
    rval <- estimate
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "rmpg"
    if (thresh) attr(rval , "thresh") <- stats::setNames(parts[, 1] , labels)
    if (poor_median) attr(rval , "poor_median") <- stats::setNames(parts[, 2] , labels)
    class(rval) <- c("cvystat" , "svystat")
    attr(rval , "lin") <- drop(lin)
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * wf
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , w , estimate , return.if , design , wf)
    if (linearized || influence || return.if != "none") attr(rval , "index") <- as.numeric(seq_len(nrow(lin)))

    rval
  }

#' @rdname svyrmpg
#' @export
svyrmpg.svyrep.design <-
  function(formula ,
           design ,
           quantiles = 0.5 ,
           percent = 0.6 ,
           na.rm = FALSE ,
           thresh = FALSE ,
           poor_median = FALSE ,
           linearized = FALSE ,
           return.replicates = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           bandwidth = "N" ,
           strict = FALSE ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_bandwidth(bandwidth)
    check_relative(percent , quantiles)
    check_design(design , prepared = TRUE)
    check_srvyr(design)
    warn_experimental(strict = strict , bandwidth = bandwidth)

    # collect income data, with one column for each variable
    incvar <- income_data(formula , design)

    # name of each estimate
    labels <- income_names(formula)

    # collect weights of the domain and of the full sample, with one column for each variable
    w <- matrix(weights(design , "sampling") , nrow(incvar) , length(labels))
    wf <- matrix(full_sample_weights(design) , nrow(incvar) , length(labels))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) {
      w[is.na(incvar)] <- 0
      wf[is.na(incvar)] <- 0
    }
    incvar[wf == 0] <- 0

    # point estimates and replicates
    estimate <- rep(NA_real_ , length(labels))
    qq <- list()
    # threshold and median income of the poor, one row for each variable
    parts <- matrix(NA_real_ , length(labels) , 2)
    for (v in seq_along(labels)) {
      # rows used by the replicates, which estimate the threshold in the full sample
      rows <- which(wf[, v] != 0)
      y <- incvar[rows , v]

      # threshold and median income of the poor of the domain
      ComputePoormed <-
        poormed_function(y , w[rows , v] != 0 , quantiles , percent , strict)
      est <- ComputePoormed(wf[rows , v])
      check_threshold(est[1] , "relq" , positive = TRUE)
      if (is.na(est[2]) && !is.na(est[1])) warn_no_poor(labels[v])
      parts[v , ] <- est
      estimate[v] <- 1 - est[2] / est[1]
      qq[[v]] <- replicate_estimates(design , wf[, v] , rows , function(wi) {
        this.est <- ComputePoormed(wi)
        # it is not defined if the threshold of the replicate is not positive
        if (isTRUE(this.est[1] <= 0)) NA_real_ else 1 - this.est[2] / this.est[1]
      })
    }
    qq <- do.call(cbind , qq)

    # compute variance. it is missing if a replicate cannot be computed
    valid <- colSums(is.na(qq)) == 0
    variance <- matrix(NA_real_ , length(labels) , length(labels) , dimnames = list(labels , labels))
    if (any(valid))
      variance[valid , valid] <-
        survey::svrVar(
          qq[, valid , drop = FALSE] ,
          design$scale ,
          design$rscales ,
          mse = design$mse ,
          coef = estimate[valid]
        )

    # linearized variables
    if (linearized || return.if != "none") {
      lin <- matrix(0 , nrow(incvar) , length(labels) , dimnames = list(rownames(design$variables) , labels))
      for (v in seq_along(labels)) {
        arpt <-
          relative_threshold(incvar[, v] , wf[, v] , "relq" , NULL , percent , quantiles , design , bandwidth)
        if (!is.na(estimate[v])) {
          medp <-
            poormed_linearized(incvar[, v] , w[, v] , arpt , design , labels[v] , strict , bandwidth)
          lin[, v] <-
            contrastinf(quote((ARPT - MEDP) / ARPT) , list(ARPT = arpt , MEDP = medp))$lin
        } else
          lin[, v] <- NA
      }
      lin[wf == 0] <- 0
    }

    # build result object
    rval <- estimate
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "rmpg"
    attr(rval , "lin") <- NA
    if (thresh) attr(rval , "thresh") <- name_values(parts[, 1] , labels)
    if (poor_median) attr(rval , "poor_median") <- name_values(parts[, 2] , labels)
    class(rval) <- c("cvystat" , "svrepstat")
    if (linearized) attr(rval , "linearized") <- lin
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , w , estimate , return.if , design , wf)
    if (linearized || return.if != "none") attr(rval , "index") <- as.numeric(seq_len(nrow(lin)))

    # keep replicates
    if (return.replicates) {
      if (length(labels) == 1) qq <- as.vector(qq) else colnames(qq) <- labels
      attr(qq , "scale") <- design$scale
      attr(qq , "rscales") <- design$rscales
      attr(qq , "mse") <- design$mse
      rval <- list(mean = rval , replicates = qq)
      class(rval) <- c("cvystat" , "svrepstat")
    }

    rval
  }

#' @rdname svyrmpg
#' @export
svyrmpg.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svyrmpg", design)
  }
