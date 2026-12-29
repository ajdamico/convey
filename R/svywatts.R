#' Watts measure of poverty
#'
#' Estimate the Watts (1968) poverty index: the mean, over the whole population, of the logarithm of the ratio between the poverty threshold and the income of each poor person, which is zero for the people who are not poor. Atkinson (1987) compares it with other poverty measures.
#'
#' @param formula a formula specifying the income variable, or several, such as \code{~ y1 + y2} (see the section \emph{Several variables})
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param type_thresh type of poverty threshold. If "abs" the threshold is fixed and given the value
#' of abs_thresh; if "relq" it is given by percent times the quantile; if "relm" it is percent times the mean.
#' @param abs_thresh poverty threshold if type_thresh is "abs". Either one value for everyone, or one value for each row of the design: a formula with a variable of the design, such as \code{abs_thresh = ~ z}, or a numeric vector. Use the formula when the thresholds vary by row, because the variable follows the rows of the design in domains. With \code{na.rm = TRUE}, rows with a missing threshold are dropped.
#' @param percent the multiple of the quantile or mean used in the poverty threshold definition
#' @param quantiles the quantile used in the poverty threshold definition
#' @param thresh return the poverty threshold value
#' @param na.rm Should cases with missing values be dropped?
#' @param deff Return the design effect (see \code{survey::svymean})
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation has no effect on the estimate.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.if Which form of the linearized variable should be returned? \code{"none"}, \code{"linearized"}, \code{"influence"}, \code{"hampel"} (the influence function) or \code{"rif"} (the recentered influence function). See the section \emph{Linearized variables and influence functions}.
#' @param bandwidth bandwidth of the estimated densities: \code{"N"} (the default), \code{"n"} or \code{"robust"}, which are the rules of \code{\link{h_fun}}, or a positive number, in the unit of the incomes. The rule \code{"robust"} is meant for incomes with a heavy upper tail. Only the default was matched with published results; the other options are experimental, and give a warning. It changes the standard errors of linearized designs, not the estimates.
#' @param strict if \code{FALSE} (the default), people with incomes equal to the poverty threshold are poor. If \code{TRUE}, only the ones with incomes below it are. \code{strict = TRUE} is experimental, and gives a warning: it was not matched with a published result that depends on it.
#' @param return.replicates Return the replicate estimates?
#' @param ... in linearized designs with \code{type_thresh = "relq"}, arguments of \code{\link[survey]{oldsvyquantile}}, of which only \code{f} can change the results, and only if \code{formula} is given by its name, as in \code{formula = ~ y}. Without it, R takes \code{f} as \code{formula}. The quantiles always use \code{method = "constant"}: another \code{method} is ignored. Replicate-weighted designs ignore all these arguments
#'
#' @details with a relative threshold (\code{type_thresh = "relq"} or \code{"relm"}), which is estimated from the full sample, you must run the \code{\link{convey_prep}} function on your survey design object immediately after creating it with the \code{svydesign} or \code{svrepdesign} function or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration. With an absolute threshold, any design works.
#'
#' For the \code{svywatts} and \code{svywattsdec} functions, zeroes and negative numbers in the analysis domain cause an error because of the logarithm function in the definition of this poverty measure.  However, zeroes and negative values in the full survey design that are outside of the domain of analysis are valid to calculate the poverty threshold because zeroes and negatives are not a problem for computing quantiles (used when \code{type_thresh = "relq"}) or means (used when \code{type_thresh = "relm"}) . Missing values are treated differently.  \code{NA} values anywhere in the full survey design (not only the subset, or the domain of analysis) will cause these quantiles and means to return \code{NA} results.  To ignore \code{NA} values throughout, set \code{na.rm = TRUE}.
#' 
#' The function stops if the threshold is zero or negative, because the measure uses its logarithm.
#'
#' @section Formulas:
#' Let \eqn{y_k} be the income of person \eqn{k}, \eqn{w_k} the sampling weight, which is zero outside the domain, \eqn{\hat{N} = \sum_k w_k} the estimated population size, \eqn{D_k} an indicator that is 1 in the domain and 0 outside it, \eqn{t} the poverty threshold, and \eqn{P_k} an indicator that is 1 if the person is poor (\eqn{y_k \leq t} or, with \code{strict = TRUE}, \eqn{y_k < t}) and 0 otherwise. The estimator is
#' \deqn{\hat{W} = \frac{1}{\hat{N}} \sum_k w_k P_k \log \left( \frac{t}{y_k} \right)}
#' With \eqn{\hat{P} = \sum_k w_k P_k / \hat{N}} the poverty rate, its linearized variable is
#' \deqn{z_k = \frac{D_k}{\hat{N}} \left[ P_k \log \left( \frac{t}{y_k} \right) - \hat{W} \right] + \frac{\hat{P}}{t} z_k^{t}}
#'
#' If the threshold is relative, its own linearized variable is \eqn{z_k^{t}}, computed from the full sample. With \code{type_thresh = "relq"}, it is the one of \code{\link{svyarpt}}. With \code{type_thresh = "relm"}, \eqn{t} is the product of \code{percent} (\eqn{\pi}) and the mean income of the full sample, \eqn{\hat{\mu}_F}, and \eqn{z_k^{t} = \pi ( y_k - \hat{\mu}_F ) / \hat{N}_F}, where \eqn{\hat{N}_F} is the sum of the weights of the full sample. With \code{type_thresh = "abs"}, \eqn{z_k^{t} = 0}.
#'
#' A person with income equal to the threshold has a gap of zero, so \code{strict} does not change the estimate. It changes \eqn{\hat{P}}, and so the standard error with a relative threshold.
#'
#' @inheritSection linearized_variables Linearized variables and influence functions
#' @inheritSection linearized_variables Several variables
#' @inheritSection linearized_variables Incomes with many equal values
#'
#' @section Comparison with published results:
#' The function reproduces the examples of Haughton and Khandker (2009, chapter 4) and, with incomes limited from below, the index that IBGE published for Brazil with the survey of family budgets (POF) of 2017-2018. No published standard error was found. The standard errors are equal to the ones computed with the formulas of Zheng (2001), for absolute and relative thresholds. Verma and Betti (2011) discuss the linearization of other poverty measures with a relative threshold.
#'
#' @return Object of class \code{cvystat}, and also \code{svystat} or, in replicate-weighted designs, \code{svrepstat}: the estimates, with the attributes \code{var}, their variance or, if there are several, their covariance matrix, and \code{statistic}, the name of the measure. The functions \code{coef}, \code{SE}, \code{vcov} and \code{confint} work on it. With \code{return.replicates = TRUE}, the result of a replicate-weighted design is a list with this object, \code{mean}, and the estimates of the replicates, \code{replicates}.
#'
#' @author Guilherme Jacob, Djalma Pessoa, and Anthony Damico
#'
#' @seealso \code{\link{svyarpt}}
#'
#' @references Jonathan Haughton and Shahidur R. Khandker (2009). \emph{Handbook on Poverty and Inequality}.
#' Washington, DC: World Bank.
#'
#' Harold W. Watts (1968). An economic definition of poverty.
#' \emph{Institute For Research on Poverty Discussion Papers}, n.5.
#' University of Wisconsin. URL \url{https://www.irp.wisc.edu/publications/dps/pdfs/dp568.pdf}.
#'
#' Buhong Zheng (2001). Statistical inference for poverty measures with relative poverty lines.
#' \emph{Journal of Econometrics}, Vol. 101, pp. 337-356.
#'
#' Vijay Verma and Gianni Betti (2011). Taylor linearization sampling errors and design effects for poverty measures
#' and other complex statistics. \emph{Journal Of Applied Statistics}, Vol.38, No.8, pp. 1549-1576,
#' DOI \doi{10.1080/02664763.2010.515674}.
#'
#' Anthony B. Atkinson (1987). On the measurement of poverty.
#' \emph{Econometrica}, Vol.55, No.4, (Jul., 1987), pp. 749-764,
#' DOI \doi{10.2307/1911028}.
#'
#' Guillaume Osier (2009). Variance estimation for complex indicators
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
#' library(survey)
#' library(laeken)
#' data(eusilc) ; names( eusilc ) <- tolower( names( eusilc ) )
#'
#' # linearized design
#'
#' des_eusilc <- svydesign( ids = ~rb030 , strata = ~db040 ,  weights = ~rb050 , data = eusilc )
#' des_eusilc <- convey_prep( des_eusilc )
#'
#' # replicate-weighted design
#' des_eusilc_rep <- as.svrepdesign( des_eusilc , type = "bootstrap" )
#' des_eusilc_rep <- convey_prep( des_eusilc_rep )
#'
#' # filter positive incomes
#' des_eusilc <- subset( des_eusilc , eqincome > 0 )
#' des_eusilc_rep <- subset( des_eusilc_rep , eqincome > 0 )
#'
#' # poverty threshold fixed
#' svywatts(~eqincome, des_eusilc ,  abs_thresh=10000)
#' # poverty threshold equal to arpt
#' svywatts(~eqincome, des_eusilc , type_thresh= "relq", thresh = TRUE)
#' # poverty threshold equal to 0.6 times the mean
#' svywatts(~eqincome, des_eusilc , type_thresh= "relm" , thresh = TRUE)
#' # using svrep.design:
#' # poverty threshold fixed
#' svywatts(~eqincome, des_eusilc_rep  ,  abs_thresh=10000)
#' # poverty threshold equal to arpt
#' svywatts(~eqincome, des_eusilc_rep  , type_thresh= "relq", thresh = TRUE)
#' # poverty threshold equal to 0.6 times the mean
#' svywatts(~eqincome, des_eusilc_rep  , type_thresh= "relm" , thresh = TRUE)
#'
#' \dontrun{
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
#' # filter positive incomes
#' dbd_eusilc <- subset( dbd_eusilc , eqincome > 0 )
#'
#' # poverty threshold fixed
#' svywatts(~eqincome, dbd_eusilc ,  abs_thresh=10000)
#' # poverty threshold equal to arpt
#' svywatts(~eqincome, dbd_eusilc , type_thresh= "relq", thresh = TRUE)
#' # poverty threshold equal to 0.6 times the mean
#' svywatts(~eqincome, dbd_eusilc , type_thresh= "relm" , thresh = TRUE)
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @export
svywatts <-
  function(formula, design, ...) {
    dots <- name_arguments(list(...) , "type_thresh")

    if ('type_thresh' %in% names(dots) &&
        !(dots[["type_thresh"]] %in% c('relq' , 'abs' , 'relm')))
      stop('type_thresh= must be "relq" "relm" or "abs".  see ?svywatts for more detail.')

    check_variables(formula)

    UseMethod("svywatts", design)

  }

#' @rdname svywatts
#' @export
svywatts.survey.design <-
  function(formula ,
           design ,
           type_thresh = "abs" ,
           abs_thresh = NULL ,
           percent = .60 ,
           quantiles = .50 ,
           thresh = FALSE ,
           na.rm = FALSE ,
           deff = FALSE ,
           linearized = FALSE ,
           influence = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           bandwidth = "N" ,
           strict = FALSE ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_bandwidth(bandwidth)
    check_relative(percent , quantiles , type_thresh)
    check_design(design , prepared = type_thresh != "abs")
    warn_experimental(strict = strict , bandwidth = bandwidth)

    # collect income data, with one column for each variable
    incvar <- income_data(formula , design)

    # name of each estimate
    labels <- income_names(formula)

    # thresholds given by the user
    abs_thresh <- absolute_threshold(type_thresh , abs_thresh , design)

    # collect weights of the domain and of the full sample, with one column for each variable
    w <- matrix(weights(design , "sampling") , nrow(incvar) , length(labels))
    wf <- matrix(full_sample_weights(design) , nrow(incvar) , length(labels))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) {
      missings <- is.na(incvar)
      if (length(abs_thresh) > 1) missings <- missings | is.na(abs_thresh)
      w[missings] <- 0
      wf[missings] <- 0
    }
    incvar[wf == 0] <- 0

    # treat non-positive incomes
    check_watts_incomes(incvar , w)

    # thresholds, point estimates and linearized variables
    estimate <- rep(NA_real_ , length(labels))
    lin <- matrix(0 , nrow(incvar) , length(labels) , dimnames = list(rownames(design$variables) , labels))
    thresh.value <- if (type_thresh == "abs") abs_thresh else name_values(rep(NA_real_ , length(labels)) , labels)
    for (v in seq_along(labels)) {
      # threshold, from the full sample
      th <-
        relative_threshold(incvar[, v] , wf[, v] , type_thresh , abs_thresh , percent , quantiles , design , bandwidth , ...)
      if (type_thresh != "abs") thresh.value[v] <- th$value
      check_threshold(rows_of(th$value , w[, v] != 0) , type_thresh , positive = TRUE)

      # measure in the domain, and its linearized variable
      estimate[v] <- CalcWatts(incvar[, v] , w[, v] , th$value , strict)
      lin[, v] <- CalcWatts_IF(incvar[, v] , w[, v] , th , strict , bandwidth)
    }
    lin[wf == 0] <- 0

    # compute variance. it is missing if the estimate cannot be computed
    valid <- colSums(!is.finite(lin * wf)) == 0 & !is.na(estimate)
    variance <- matrix(NA_real_ , length(labels) , length(labels) , dimnames = list(labels , labels))
    if (any(valid))
      variance[valid , valid] <-
        linearized_variance((lin * wf)[, valid , drop = FALSE] , design)
    variance[is.nan(variance)] <- NA

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , wf , replace = identical(deff , "replace"))

    # build result object
    rval <- estimate
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "watts"
    if (thresh) attr(rval , "thresh") <- thresh.value
    class(rval) <- c("cvystat" , "svystat")
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * wf
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , w , estimate , return.if , design , wf)
    if (linearized || influence || return.if != "none")
      attr(rval , "index") <-
        if (is.null(design$full_weights)) row_numbers(design$variables)
        else as.numeric(seq_len(nrow(lin)))
    if (is.character(deff) || deff) attr(rval , "deff") <- deff.estimate

    rval
  }

#' @rdname svywatts
#' @export
svywatts.svyrep.design <-
  function(formula ,
           design ,
           type_thresh = "abs" ,
           abs_thresh = NULL ,
           percent = .60 ,
           quantiles = .50 ,
           thresh = FALSE ,
           na.rm = FALSE ,
           deff = FALSE ,
           linearized = FALSE ,
           return.replicates = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           bandwidth = "N" ,
           strict = FALSE ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_bandwidth(bandwidth)
    check_relative(percent , quantiles , type_thresh)
    check_design(design , prepared = type_thresh != "abs")
    warn_experimental(strict = strict , bandwidth = bandwidth)

    # collect income data, with one column for each variable
    incvar <- income_data(formula , design)

    # name of each estimate
    labels <- income_names(formula)

    # thresholds given by the user
    abs_thresh <- absolute_threshold(type_thresh , abs_thresh , design)

    # collect weights of the domain and of the full sample, with one column for each variable
    w <- matrix(weights(design , "sampling") , nrow(incvar) , length(labels))
    wf <- matrix(full_sample_weights(design) , nrow(incvar) , length(labels))

    # treat missing values: rows with a weight of zero do not count
    missings <- is.na(incvar)
    if (length(abs_thresh) > 1) missings <- missings | is.na(abs_thresh)
    missings <- na.rm & missings
    w[missings] <- 0
    wf[missings] <- 0

    # rows used by the estimate or by a replicate
    used <- replicate_rows(design , wf , missings)
    incvar[!used] <- 0

    # treat non-positive incomes
    check_watts_incomes(incvar , 1 * (used & (w != 0 | wf == 0)))

    # measure in the domain, with the threshold of the full sample
    estimate <- rep(NA_real_ , length(labels))
    qq <- list()
    thresh.value <- if (type_thresh == "abs") abs_thresh else name_values(rep(NA_real_ , length(labels)) , labels)
    for (v in seq_along(labels)) {
      this.rep <-
        replicate_threshold_measure(
          incvar[, v] , w[, v] , wf[, v] , used[, v] , design , type_thresh , abs_thresh , percent , quantiles ,
          function(y , w , thresh) CalcWatts(y , w , thresh , strict) ,
          positive = TRUE
        )
      estimate[v] <- this.rep$estimate
      qq[[v]] <- this.rep$replicates
      if (type_thresh != "abs") thresh.value[v] <- this.rep$thresh
    }
    qq <- do.call(cbind , qq)
    incvar[wf == 0] <- 0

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
    if (linearized || return.if != "none" || is.character(deff) || deff) {
      lin <- matrix(0 , nrow(incvar) , length(labels) , dimnames = list(rownames(design$variables) , labels))
      for (v in seq_along(labels))
        lin[, v] <-
          CalcWatts_IF(
            incvar[, v] , w[, v] ,
            relative_threshold(incvar[, v] , wf[, v] , type_thresh , abs_thresh , percent , quantiles , design , bandwidth) , strict , bandwidth
          )
      lin[wf == 0] <- 0
    }

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , wf , replace = identical(deff , "replace"))

    # build result object
    rval <- estimate
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "watts"
    if (thresh) attr(rval , "thresh") <- thresh.value
    class(rval) <- c("cvystat" , "svrepstat")
    if (linearized) attr(rval , "linearized") <- lin
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , w , estimate , return.if , design , wf)
    if (linearized || return.if != "none")
      attr(rval , "index") <-
        if (is.null(design$full_weights)) row_numbers(design$variables)
        else as.numeric(seq_len(nrow(lin)))

    # keep replicates
    if (return.replicates) {
      if (length(labels) == 1) qq <- as.vector(qq) else colnames(qq) <- labels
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

#' @rdname svywatts
#' @export
svywatts.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svywatts", design)
  }

check_watts_incomes <- function(y , w) {
  if (any(y[w != 0] <= 0 , na.rm = TRUE))
    stop(
      "The Watts measure is defined for strictly positive variables only.\nNegative and zero values not allowed."
    )
}

# estimation function. only the poor have a gap.
CalcWatts <- function(y , w , thresh , strict = FALSE) {
  if ((anyNA(y) || anyNA(thresh)) && anyNA((y + thresh)[w != 0])) return(NA_real_)
  poor <- which(is_poor(y , thresh , strict) & w != 0)
  sum(w[poor] * log(rows_of(thresh , poor) / y[poor])) / sum(w)
}

# logarithm of the ratio of the threshold to the income of the poor
CalcWatts_Score <- function(y , thresh , strict = FALSE)
  ifelse(is_poor(y , thresh , strict) , log(thresh / y) , 0)

# linearized function. threshold is a list with the value and the linearized
# variable of the threshold.
CalcWatts_IF <- function(y , w , threshold , strict = FALSE , bandwidth = "N")
  threshold_mean_linearized(
    y ,
    w ,
    CalcWatts(y , w , threshold$value , strict) ,
    threshold ,
    h = function(y , thresh) CalcWatts_Score(y , thresh , strict) ,
    dh = function(y , thresh) ifelse(is_poor(y , thresh , strict) , 1 / thresh , 0) ,
    bandwidth = bandwidth
  )
