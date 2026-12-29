#' FGT measure of poverty
#'
#' Estimate the FGT measure.
#'
#' @param formula a formula specifying the income variable, or several, such as \code{~ y1 + y2} (see the section \emph{Several variables})
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param type_thresh type of poverty threshold. If "abs" the threshold is fixed and given the value
#' of abs_thresh; if "relq" it is given by percent times the quantile; if "relm" it is percent times the mean.
#' @param abs_thresh poverty threshold if type_thresh is "abs". Either one value for everyone, or one value for each row of the design: a formula with a variable of the design, such as \code{abs_thresh = ~ z}, or a numeric vector. Use the formula when the thresholds vary by row, because the variable follows the rows of the design in domains. With \code{na.rm = TRUE}, rows with a missing threshold are dropped.
#' @param g If g=0 estimates the headcount ratio; If g=1 estimates the average normalised poverty gap, and if g=2 estimates the average squared normalised poverty gap. It must be an integer, zero or larger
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
#' The FGT poverty measures have three special cases.
#' When \code{g = 0}, the FGT measure is the headcount poverty rate, assigning the same "poverty-weight" to all persons with incomes up to the poverty line.
#' When \code{g = 1}, it becomes the poverty gap ratio, a measure which accounts for the intensity of income shortfall among the poor.
#' When \code{g = 2}, it becomes the squared poverty gap ratio, a measure that also accounts for inequality of poverty intensity across the poor.
#' The \code{g} is a poverty sensitivity parameter, adding more weight to people with greater income shortfalls as it increases.
#'
#' With the default, \code{strict = FALSE}, people with incomes equal to the poverty threshold count as poor. With \code{g = 0}, they enter the variance of a relative threshold only through the density of the incomes at the threshold.
#'
#' With \code{g > 0}, the function stops if the threshold is zero or negative, because the measure divides by it. With \code{g = 0}, it gives a warning if a relative threshold is zero or negative.
#'
#' @section Formulas:
#' Let \eqn{y_k} be the income of person \eqn{k}, \eqn{w_k} the sampling weight, which is zero outside the domain, \eqn{\hat{N} = \sum_k w_k} the estimated population size, \eqn{D_k} an indicator that is 1 in the domain and 0 outside it, \eqn{t} the poverty threshold, and \eqn{P_k} an indicator that is 1 if the person is poor (\eqn{y_k \leq t} or, with \code{strict = TRUE}, \eqn{y_k < t}) and 0 otherwise. The estimator is
#' \deqn{\hat{P}_g = \frac{1}{\hat{N}} \sum_k w_k P_k \left( \frac{t - y_k}{t} \right)^g}
#' and its linearized variable is
#' \deqn{z_k = \frac{D_k}{\hat{N}} \left[ P_k \left( \frac{t - y_k}{t} \right)^g - \hat{P}_g \right] + \hat{P}_g' z_k^{t}}
#' where \eqn{\hat{P}_g'} is the derivative of the measure with respect to the threshold. With \eqn{g = 0}, it is the density of the incomes of the domain at the threshold, \eqn{\hat{f} ( t )} (see \code{\link{h_fun}}). With \eqn{g \geq 1}, it is
#' \deqn{\hat{P}_g' = \frac{1}{\hat{N}} \sum_k w_k P_k \, g \left( \frac{t - y_k}{t} \right)^{g - 1} \frac{y_k}{t^2}}
#'
#' If the threshold is relative, its own linearized variable is \eqn{z_k^{t}}, computed from the full sample. With \code{type_thresh = "relq"}, it is the one of \code{\link{svyarpt}}. With \code{type_thresh = "relm"}, \eqn{t} is the product of \code{percent} (\eqn{\pi}) and the mean income of the full sample, \eqn{\hat{\mu}_F}, and \eqn{z_k^{t} = \pi ( y_k - \hat{\mu}_F ) / \hat{N}_F}, where \eqn{\hat{N}_F} is the sum of the weights of the full sample. With \code{type_thresh = "abs"}, \eqn{z_k^{t} = 0}.
#'
#' @inheritSection linearized_variables Linearized variables and influence functions
#' @inheritSection linearized_variables Several variables
#' @inheritSection linearized_variables Incomes with many equal values
#'
#' @return Object of class \code{cvystat}, and also \code{svystat} or, in replicate-weighted designs, \code{svrepstat}: the estimates, with the attributes \code{var}, their variance or, if there are several, their covariance matrix, and \code{statistic}, the name of the measure. The functions \code{coef}, \code{SE}, \code{vcov} and \code{confint} work on it. With \code{return.replicates = TRUE}, the result of a replicate-weighted design is a list with this object, \code{mean}, and the estimates of the replicates, \code{replicates}.
#'
#' @author Djalma Pessoa, Anthony Damico, and Guilherme Jacob
#'
#' @seealso \code{\link{svyarpt}}
#'
#' @references James Foster, Joel Greer and Erik Thorbecke (1984). A class of decomposable poverty measures.
#' \emph{Econometrica}, Vol.52, No.3, pp. 761-766.
#'
#' Y.G. Berger and C. J. Skinner (2003), Variance estimation for a low income proportion.
#' \emph{Journal of the Royal Statistical Society: Series C (Applied Statistics)}, Vol. 52, No. 4, pp. 457-468.
#' DOI \doi{10.1111/1467-9876.00417}
#'
#' Buhong Zheng (2001). Statistical inference for poverty measures with relative poverty lines.
#' \emph{Journal of Econometrics}, Vol. 101, pp. 337-356.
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
#' # headcount ratio, poverty threshold fixed
#' svyfgt(~eqincome, des_eusilc, g=0,  abs_thresh=10000)
#' # poverty gap index, poverty threshold fixed
#' svyfgt(~eqincome, des_eusilc, g=1,  abs_thresh=10000)
#' # headcount ratio, with a different poverty threshold in each region
#' des_eusilc <-
#'   update( des_eusilc , z = ifelse( db040 %in% c( "Vienna" , "Tyrol" ) , 11000 , 10000 ) )
#' svyfgt(~eqincome, des_eusilc, g=0,  abs_thresh = ~z)
#' svyby(~eqincome, ~db040, des_eusilc, svyfgt, g=0,  abs_thresh = ~z)
#' # headcount ratio, poverty threshold equal to arpt
#' svyfgt(~eqincome, des_eusilc, g=0, type_thresh= "relq" , thresh = TRUE)
#' # poverty gap index, poverty threshold equal to arpt
#' svyfgt(~eqincome, des_eusilc, g=1, type_thresh= "relq", thresh = TRUE)
#' # headcount ratio, poverty threshold equal to .6 times the mean
#' svyfgt(~eqincome, des_eusilc, g=0, type_thresh= "relm", thresh = TRUE)
#' # poverty gap index, poverty threshold equal to 0.6 times the mean
#' svyfgt(~eqincome, des_eusilc, g=1, type_thresh= "relm" , thresh = TRUE)
#'
#' #  using svrep.design:
#' # headcount ratio, poverty threshold fixed
#' svyfgt(~eqincome, des_eusilc_rep, g=0,  abs_thresh=10000)
#' # poverty gap index, poverty threshold fixed
#' svyfgt(~eqincome, des_eusilc, g=1,  abs_thresh=10000)
#' # headcount ratio, poverty threshold equal to arpt
#' svyfgt(~eqincome, des_eusilc_rep, g=0, type_thresh= "relq" , thresh = TRUE)
#' # poverty gap index, poverty threshold equal to arpt
#' svyfgt(~eqincome, des_eusilc, g=1, type_thresh= "relq", thresh = TRUE)
#' # headcount ratio, poverty threshold equal to .6 times the mean
#' svyfgt(~eqincome, des_eusilc_rep, g=0, type_thresh= "relm" , thresh = TRUE)
#' # poverty gap index, poverty threshold equal to 0.6 times the mean
#' svyfgt(~eqincome, des_eusilc_rep, g=1, type_thresh= "relm", thresh = TRUE)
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
#'
#' dbd_eusilc <- convey_prep( dbd_eusilc )
#'
#' # headcount ratio, poverty threshold fixed
#' svyfgt(~eqincome, dbd_eusilc, g=0, abs_thresh=10000)
#' # poverty gap index, poverty threshold fixed
#' svyfgt(~eqincome, dbd_eusilc, g=1, abs_thresh=10000)
#' # headcount ratio, poverty threshold equal to arpt
#' svyfgt(~eqincome, dbd_eusilc, g=0, type_thresh= "relq", thresh = TRUE)
#' # poverty gap index, poverty threshold equal to arpt
#' svyfgt(~eqincome, dbd_eusilc, g=1, type_thresh= "relq")
#' # headcount ratio, poverty threshold equal to .6 times the mean
#' svyfgt(~eqincome, dbd_eusilc, g=0, type_thresh= "relm")
#' # poverty gap index, poverty threshold equal to 0.6 times the mean
#' svyfgt(~eqincome, dbd_eusilc, g=1, type_thresh= "relm")
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @export
svyfgt <-
  function(formula, design, ...) {
    dots <- name_arguments(list(...) , c("g" , "type_thresh"))

    if (!('g' %in% names(dots)))
      stop("g= parameter must be specified")

    check_one_number(dots[["g"]] , "g")
    if (is.na(dots[["g"]]) ||
        !((dots[["g"]] >= 0) &
          (dots[["g"]] %% 1 == 0)))
      stop("g= must be an integer greater or equal to 0")

    if ('type_thresh' %in% names(dots) &&
        !(dots[["type_thresh"]] %in% c('relq' , 'abs' , 'relm')))
      stop('type_thresh= must be "relq" "relm" or "abs".  see ?svyfgt for more detail.')

    check_variables(formula)

    UseMethod("svyfgt", design)

  }

#' @rdname svyfgt
#' @export
svyfgt.survey.design <-
  function(formula ,
           design ,
           g ,
           type_thresh = "abs" ,
           abs_thresh = NULL ,
           percent = .60 ,
           quantiles = .50 ,
           na.rm = FALSE ,
           thresh = FALSE ,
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

    # thresholds, point estimates and linearized variables
    estimate <- rep(NA_real_ , length(labels))
    lin <- matrix(0 , nrow(incvar) , length(labels) , dimnames = list(rownames(design$variables) , labels))
    thresh.value <- if (type_thresh == "abs") abs_thresh else name_values(rep(NA_real_ , length(labels)) , labels)
    for (v in seq_along(labels)) {
      # threshold, from the full sample
      th <-
        relative_threshold(incvar[, v] , wf[, v] , type_thresh , abs_thresh , percent , quantiles , design , bandwidth , ...)
      if (type_thresh != "abs") thresh.value[v] <- th$value
      check_threshold(rows_of(th$value , w[, v] != 0) , type_thresh , positive = g > 0)

      # measure in the domain, and its linearized variable
      estimate[v] <- CalcFGT(incvar[, v] , w[, v] , g , th$value , strict)
      lin[, v] <- CalcFGT_IF(incvar[, v] , w[, v] , g , th , strict , bandwidth)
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
    attr(rval , "statistic") <- paste0("fgt" , g)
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

#' @rdname svyfgt
#' @export
svyfgt.svyrep.design <-
  function(formula ,
           design ,
           g ,
           type_thresh = "abs" ,
           abs_thresh = NULL ,
           percent = .60 ,
           quantiles = .50 ,
           na.rm = FALSE ,
           thresh = FALSE ,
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

    # measure in the domain, with the threshold of the full sample
    estimate <- rep(NA_real_ , length(labels))
    qq <- list()
    thresh.value <- if (type_thresh == "abs") abs_thresh else name_values(rep(NA_real_ , length(labels)) , labels)
    for (v in seq_along(labels)) {
      this.rep <-
        replicate_threshold_measure(
          incvar[, v] , w[, v] , wf[, v] , used[, v] , design , type_thresh , abs_thresh , percent , quantiles ,
          function(y , w , thresh) CalcFGT(y , w , g , thresh , strict) ,
          positive = g > 0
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
          CalcFGT_IF(
            incvar[, v] , w[, v] , g ,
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
    attr(rval , "statistic") <- paste0("fgt" , g)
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

#' @rdname svyfgt
#' @export
svyfgt.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svyfgt", design)
  }

# estimation function. only the poor have a gap.
CalcFGT <- function(y , w , g , thresh , strict = FALSE) {
  if ((anyNA(y) || anyNA(thresh)) && anyNA((y + thresh)[w != 0])) return(NA_real_)
  poor <- which(is_poor(y , thresh , strict))
  weighted_total(CalcFGT_Score(y[poor] , g , rows_of(thresh , poor) , strict) , w[poor]) / sum(w)
}

# normalized poverty gap to the power g
CalcFGT_Score <- function(y , g , thresh , strict = FALSE) {
  poor <- is_poor(y , thresh , strict)
  # the gap of the others is negative or infinite, and does not have all the powers
  gap <- ifelse(poor , (thresh - y) / thresh , 0)
  (if (g == 1) gap else gap ^ g) * poor
}

# linearized function. threshold is a list with the value and the linearized
# variable of the threshold.
CalcFGT_IF <- function(y , w , g , threshold , strict = FALSE , bandwidth = "N")
  threshold_mean_linearized(
    y ,
    w ,
    CalcFGT(y , w , g , threshold$value , strict) ,
    threshold ,
    h = function(y , thresh) CalcFGT_Score(y , g , thresh , strict) ,
    dh = function(y , thresh)
      if (isTRUE(g == 0)) 0 * y
    else
      ifelse(is_poor(y , thresh , strict) ,
             g * (((thresh - y) / thresh) ^ (g - 1)) * (y / (thresh ^ 2)) ,
             0) ,
    # only the poverty rate jumps at the threshold
    jump = if (isTRUE(g == 0)) 1 else 0 ,
    bandwidth = bandwidth
  )
