#' Median income of the poor
#'
#' Estimate the median income of the people with incomes up to the at-risk-of-poverty threshold (see \code{\link{svyarpt}}). The gap between this median and the threshold is estimated by \code{\link{svyrmpg}}.
#'
#'
#' @param formula a formula specifying the income variable, or several, such as \code{~ y1 + y2} (see the section \emph{Several variables})
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param quantiles income quantile, usually .5 (median)
#' @param percent fraction of the quantile, usually .60
#' @param na.rm Should cases with missing values be dropped?
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation has no effect on the estimate.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.if Which form of the linearized variable should be returned? \code{"none"}, \code{"linearized"}, \code{"influence"}, \code{"hampel"} (the influence function) or \code{"rif"} (the recentered influence function). See the section \emph{Linearized variables and influence functions}.
#' @param bandwidth bandwidth of the estimated densities: \code{"N"} (the default), \code{"n"} or \code{"robust"}, which are the rules of \code{\link{h_fun}}, or a positive number, in the unit of the incomes. The rule \code{"robust"} is meant for incomes with a heavy upper tail. Only the default was matched with published results; the other options are experimental, and give a warning. It changes the standard errors of linearized designs, not the estimates.
#' @param strict if \code{FALSE} (the default), people with incomes equal to the poverty threshold are poor. If \code{TRUE}, only the ones with incomes below it are. \code{strict = TRUE} is experimental, and gives a warning: it was not matched with a published result that depends on it.
#' @param return.replicates Return the replicate estimates?
#' @param ... in linearized designs, arguments of \code{\link[survey]{oldsvyquantile}}, of which only \code{f} can change the results, and only if \code{formula} is given by its name, as in \code{formula = ~ y}. Without it, R takes \code{f} as \code{formula}. The quantiles always use \code{method = "constant"}: another \code{method} is ignored. Replicate-weighted designs ignore all these arguments
#'
#' @details the poverty threshold is estimated from the full sample, so you must run the \code{\link{convey_prep}} function on your survey design object immediately after creating it with the \code{svydesign} or \code{svrepdesign} function or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration.
#'
#' If all the poor people of the domain have incomes of zero, the median is zero and the standard error is missing in linearized designs, with a warning, because the density cannot be estimated where many people have the same income.
#'
#' If the threshold is zero or negative, as it can be with net wealth or profits, there is a warning: 60\% of a negative median is above the median.
#'
#' @section Formulas:
#' Let \eqn{y_k} be the income of person \eqn{k}, \eqn{w_k} the sampling weight, which is zero outside the domain, \eqn{\hat{N} = \sum_k w_k} the estimated population size, \eqn{D_k} an indicator that is 1 in the domain and 0 outside it, \eqn{t} the poverty threshold, and \eqn{P_k} an indicator that is 1 if the person is poor (\eqn{y_k \leq t} or, with \code{strict = TRUE}, \eqn{y_k < t}) and 0 otherwise. Let \eqn{\hat{P}} be the poverty rate of the domain and \eqn{z_k^{P}} its linearized variable, both given in \code{\link{svyarpr}}, and \eqn{\hat{f} ( x )} the estimated density of the incomes of the domain at \eqn{x} (see \code{\link{h_fun}}). The estimator \eqn{\hat{m}} is the median of the incomes of the poor of the domain. With \eqn{A_k} an indicator that is 1 if \eqn{y_k \leq \hat{m}} and 0 otherwise, its linearized variable is
#' \deqn{z_k = \frac{1}{\hat{f} ( \hat{m} )} \left( \frac{z_k^{P}}{2} - \frac{D_k ( A_k - \hat{P} / 2 )}{\hat{N}} \right)}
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
#' svypoormed( ~eqincome , design = des_eusilc )
#'
#' # replicate-weighted design
#' des_eusilc_rep <- as.svrepdesign( des_eusilc , type = "bootstrap" )
#' des_eusilc_rep <- convey_prep( des_eusilc_rep )
#'
#' svypoormed( ~eqincome , design = des_eusilc_rep )
#'
#' \dontrun{
#'
#' # linearized design using a variable with missings
#' svypoormed( ~ py010n , design = des_eusilc )
#' svypoormed( ~ py010n , design = des_eusilc , na.rm = TRUE )
#' # replicate-weighted design using a variable with missings
#' svypoormed( ~ py010n , design = des_eusilc_rep )
#' svypoormed( ~ py010n , design = des_eusilc_rep , na.rm = TRUE )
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
#' svypoormed( ~ eqincome , design = dbd_eusilc )
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @export
svypoormed <-
  function(formula, design, ...) {
    check_variables(formula)
    UseMethod("svypoormed", design)
  }

#' @rdname svypoormed
#' @export
svypoormed.survey.design <-
  function(formula ,
           design ,
           quantiles = 0.5 ,
           percent = 0.6 ,
           na.rm = FALSE ,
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
    for (v in seq_along(labels)) {
      # threshold, from the full sample
      arpt <-
        relative_threshold(incvar[, v] , wf[, v] , "relq" , NULL , percent , quantiles , design , bandwidth)
      check_threshold(arpt$value , "relq")

      # median income of the poor of the domain, and its linearized variable
      medp <-
        poormed_linearized(incvar[, v] , w[, v] , arpt , design , labels[v] , strict , bandwidth , ...)
      estimate[v] <- medp$value
      lin[, v] <- medp$lin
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
    attr(rval , "statistic") <- "poormed"
    class(rval) <- c("cvystat" , "svystat")
    attr(rval , "lin") <- drop(lin)
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * wf
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , w , estimate , return.if , design , wf)
    if (linearized || influence || return.if != "none") attr(rval , "index") <- as.numeric(seq_len(nrow(lin)))

    rval
  }

#' @rdname svypoormed
#' @export
svypoormed.svyrep.design <-
  function(formula ,
           design ,
           quantiles = 0.5 ,
           percent = 0.6 ,
           na.rm = FALSE ,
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
    for (v in seq_along(labels)) {
      # rows used by the replicates, which estimate the threshold in the full sample
      rows <- which(wf[, v] != 0)
      y <- incvar[rows , v]

      # threshold and median income of the poor of the domain
      ComputePoormed <-
        poormed_function(y , w[rows , v] != 0 , quantiles , percent , strict)
      est <- ComputePoormed(wf[rows , v])
      check_threshold(est[1] , "relq")
      if (is.na(est[2]) && !is.na(est[1])) warn_no_poor(labels[v])
      estimate[v] <- est[2]
      qq[[v]] <-
        replicate_estimates(design , wf[, v] , rows , function(wi) ComputePoormed(wi)[2])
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
        if (!is.na(estimate[v]))
          lin[, v] <-
            poormed_linearized(incvar[, v] , w[, v] , arpt , design , labels[v] , strict , bandwidth)$lin
        else
          lin[, v] <- NA
      }
      lin[wf == 0] <- 0
    }

    # build result object
    rval <- estimate
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "poormed"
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

#' @rdname svypoormed
#' @export
svypoormed.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svypoormed", design)
  }

warn_no_poor <- function(varname)
  warning(
    paste(
      "zero records in the set of poor people.  determine the poverty threshold by running svyarpt on ~" ,
      varname
    )
  )

warn_zero_poor <- function(varname)
  warning(
    paste0(
      "all the poor people have incomes of zero in ~ " ,
      varname ,
      ", so the linearized variable cannot be computed. the standard error of linearized designs is missing."
    )
  )

# median income of the poor of a domain and its linearized variable
poormed_linearized <- function(y , w , arpt , design , varname , strict = FALSE , bandwidth = "N" , ...) {
  missing.result <- list(value = NA_real_ , lin = rep(NA_real_ , length(y)))

  # if arpt is NA
  if (is.na(arpt$value)) return(missing.result)

  # if there are no poor people, return a missing value
  poor <- w != 0 & is_poor(y , arpt$value , strict)
  if (!any(poor)) {
    warn_no_poor(varname)
    return(missing.result)
  }

  # if all of them have zero incomes, the median is zero, but there is no density at it
  if (all(y[poor] == 0)) {
    warn_zero_poor(varname)
    return(list(value = 0 , lin = missing.result$lin))
  }

  value <- domain_quantile(y , ifelse(poor , w , 0) , design , 0.5 , ...)

  # linearize cdf of medp
  arpr <- arpr_linearized(y , w , arpt , strict , bandwidth)
  ifmedp <- (w != 0) * ((y <= value) - 0.5 * arpr$value) / sum(w)

  # linearize median of poor
  list(value = value ,
       lin = (0.5 * arpr$lin - ifmedp) / kernel_density(y , w , value , bandwidth))
}

# function that computes the threshold and the median income of the poor of the
# domain d, for each set of weights of the full sample
poormed_function <- function(y , d , quantiles , percent , strict = FALSE) {
  qfun <- quantile_function(y)
  y.domain <- y[d]
  qfun.domain <- quantile_function(y.domain)
  function(wf) {
    thresh <- relative_line(percent , qfun(wf , quantiles))
    if (is.na(thresh)) return(c(NA_real_ , NA_real_))
    poor <- !is.na(y.domain) & is_poor(y.domain , thresh , strict)
    c(thresh , qfun.domain(wf[d] * poor , 0.5))
  }
}
