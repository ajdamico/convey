#' Watts poverty index decomposition
#'
#' Estimate the Watts (1968) poverty measure and its components
#'
#' @param formula a formula specifying the income variable
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param type_thresh type of poverty threshold. If "abs" the threshold is fixed and given the value
#' of abs_thresh; if "relq" it is given by percent times the quantile; if "relm" it is percent times the mean.
#' @param abs_thresh poverty threshold if type_thresh is "abs". Either one value for everyone, or one value for each row of the design: a formula with a variable of the design, such as \code{abs_thresh = ~ z}, or a numeric vector. Use the formula when the thresholds vary by row, because the variable follows the rows of the design in domains. With \code{na.rm = TRUE}, rows with a missing threshold are dropped.
#' @param percent the multiple of the quantile or mean used in the poverty threshold definition
#' @param quantiles the quantile used in the poverty threshold definition
#' @param thresh return the poverty threshold value
#' @param na.rm Should cases with missing values be dropped?
#' @param return.replicates Return the replicate estimates?
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation has no effect on the estimate.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.if Which form of the linearized variable should be returned? \code{"none"}, \code{"linearized"}, \code{"influence"}, \code{"hampel"} (the influence function) or \code{"rif"} (the recentered influence function). See the section \emph{Linearized variables and influence functions}.
#' @param bandwidth bandwidth of the estimated densities: \code{"N"} (the default), \code{"n"} or \code{"robust"}, which are the rules of \code{\link{h_fun}}, or a positive number, in the unit of the incomes. The rule \code{"robust"} is meant for incomes with a heavy upper tail. Only the default was matched with published results; the other options are experimental, and give a warning. It changes the standard errors of linearized designs, not the estimates.
#' @param strict if \code{FALSE} (the default), people with incomes equal to the poverty threshold are poor. If \code{TRUE}, only the ones with incomes below it are. \code{strict = TRUE} is experimental, and gives a warning: it was not matched with a published result that depends on it.
#' @param deff Return the design effect (see \code{survey::svymean})
#' @param ... additional arguments. Currently not used.
#'
#'
#' @details with a relative threshold (\code{type_thresh = "relq"} or \code{"relm"}), which is estimated from the full sample, you must run the \code{\link{convey_prep}} function on your survey design object immediately after creating it with the \code{svydesign} or \code{svrepdesign} function or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration. With an absolute threshold, any design works.
#'
#' For the \code{svywatts} and \code{svywattsdec} functions, zeroes and negative numbers in the analysis domain cause an error because of the logarithm function in the definition of this poverty measure.  However, zeroes and negative values in the full survey design that are outside of the domain of analysis are valid to calculate the poverty threshold because zeroes and negatives are not a problem for computing quantiles (used when \code{type_thresh = "relq"}) or means (used when \code{type_thresh = "relm"}) . Missing values are treated differently.  \code{NA} values anywhere in the full survey design (not only the subset, or the domain of analysis) will cause these quantiles and means to return \code{NA} results.  To ignore \code{NA} values throughout, set \code{na.rm = TRUE}.
#' 
#' The function stops if the threshold is zero or negative, because the measure uses its logarithm.
#'
#' @section Formulas:
#' Let \eqn{\hat{W}} be the Watts index, given with its linearized variable in \code{\link{svywatts}}, and \eqn{\hat{P}_0} and \eqn{\hat{P}_1} the FGT measures with parameters 0 and 1, given with theirs in \code{\link{svyfgt}}. The other two components are the Watts poverty gap ratio, \eqn{\hat{Q}}, and the Theil-L index of the incomes of the poor, \eqn{\hat{L}}:
#' \deqn{\hat{Q} = \log \left( \frac{\hat{P}_0}{\hat{P}_0 - \hat{P}_1} \right)}
#' \deqn{\hat{L} = \frac{\hat{W}}{\hat{P}_0} - \hat{Q}}
#' so that \eqn{\hat{W} = \hat{P}_0 ( \hat{Q} + \hat{L} )}. Both are functions of the three measures, so their linearized variables are the sums of the ones of the measures times the partial derivatives.
#'
#' People with incomes equal to the threshold are poor in all the components, unless \code{strict = TRUE}.
#'
#' @inheritSection linearized_variables Linearized variables and influence functions
#' @inheritSection linearized_variables Incomes with many equal values
#'
#' @section Comparison with published results:
#' The components follow the formula of Blackburn (1989). No published values of these components were found, with or without standard errors.
#'
#' The function was verified through measures that were compared with published results. The estimates and the standard errors of the four components are equal to the ones computed from \code{\link{svywatts}} and from \code{\link{svyfgt}}, with \code{g} equal to 0 and 1, and the delta method on their linearized variables. This was done with absolute lines and with lines relative to the median and to the mean, in the full sample and in a domain.
#'
#' @return Object of class \code{cvystat}, and also \code{svystat} or, in replicate-weighted designs, \code{svrepstat}: the estimates of the Watts index, FGT(0), the Watts poverty gap ratio and Theil(poor incomes), with the attributes \code{var}, their covariance matrix, and \code{statistic}, the name of the measure. The functions \code{coef}, \code{SE}, \code{vcov} and \code{confint} work on it. With \code{return.replicates = TRUE}, the result of a replicate-weighted design is a list with this object, \code{mean}, and the estimates of the replicates, \code{replicates}.
#'
#' @author Guilherme Jacob, Djalma Pessoa, and Anthony Damico
#'
#' @seealso \code{\link{svywatts}}, \code{\link{svyfgt}}
#'
#' @references McKinley L. Blackburn (1989). Poverty measurement: an index related to a Theil measure of inequality.
#' \emph{Journal of Business & Economic Statistics}, Vol.7, No.4, pp. 475-481,
#' DOI \doi{10.1080/07350015.1989.10509760}.
#'
#' Satya R. Chakravarty, Joseph Deutsch and Jacques Silber (2008).
#' On the Watts multidimensional poverty index and its decomposition.
#' \emph{World Development}, Vol.36, No.6, pp.1067-1077.
#'
#' Harold W. Watts (1968). An economic definition of poverty.
#' \emph{Institute For Research on Poverty Discussion Papers}, n.5.
#' University of Wisconsin. URL \url{https://www.irp.wisc.edu/publications/dps/pdfs/dp568.pdf}.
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
#' # absolute poverty threshold
#' svywattsdec(~eqincome, des_eusilc, abs_thresh=10000)
#' # poverty threshold equal to arpt
#' svywattsdec(~eqincome, des_eusilc, type_thresh= "relq" , thresh = TRUE)
#' # poverty threshold equal to 0.6 times the mean
#' svywattsdec(~eqincome, des_eusilc, type_thresh= "relm" , thresh = TRUE)
#'
#' #  using svrep.design:
#' # absolute poverty threshold
#' svywattsdec(~eqincome, des_eusilc_rep, abs_thresh=10000)
#' # poverty threshold equal to arpt
#' svywattsdec(~eqincome, des_eusilc_rep, type_thresh= "relq" , thresh = TRUE)
#' # poverty threshold equal to 0.6 times the mean
#' svywattsdec(~eqincome, des_eusilc_rep, type_thresh= "relm" , thresh = TRUE)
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
#' dbd_eusilc <- subset( dbd_eusilc , eqincome > 0 )
#'
#' # absolute poverty threshold
#' svywattsdec(~eqincome, dbd_eusilc, abs_thresh=10000)
#' # poverty threshold equal to arpt
#' svywattsdec(~eqincome, dbd_eusilc, type_thresh= "relq" , thresh = TRUE)
#' # poverty threshold equal to 0.6 times the mean
#' svywattsdec(~eqincome, dbd_eusilc, type_thresh= "relm" , thresh = TRUE)
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @export
svywattsdec <-
  function(formula, design, ...) {
    dots <- name_arguments(list(...) , "type_thresh")

    if ('type_thresh' %in% names(dots) &&
        !(dots[["type_thresh"]] %in% c('relq' , 'abs' , 'relm')))
      stop('type_thresh= must be "relq" "relm" or "abs". see ?svywattsdec for more detail.')

    check_one_variable(formula)

    UseMethod("svywattsdec", design)

  }

#' @rdname svywattsdec
#' @export
svywattsdec.survey.design <-
  function(formula,
           design,
           type_thresh = "abs",
           abs_thresh = NULL,
           percent = .60,
           quantiles = .50,
           na.rm = FALSE,
           thresh = FALSE ,
           linearized = FALSE ,
           influence = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           bandwidth = "N" ,
           strict = FALSE ,
           deff = FALSE ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_bandwidth(bandwidth)
    check_relative(percent , quantiles , type_thresh)
    check_design(design , prepared = type_thresh != "abs")
    warn_experimental(strict = strict , bandwidth = bandwidth)

    # collect income data
    incvar <- income_data(formula , design)[, 1]

    # thresholds given by the user
    abs_thresh <- absolute_threshold(type_thresh , abs_thresh , design)

    # collect weights of the domain and of the full sample
    w <- as.vector(weights(design , "sampling"))
    wf <- full_sample_weights(design)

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

    # threshold, from the full sample
    th <-
      relative_threshold(incvar , wf , type_thresh , abs_thresh , percent , quantiles , design , bandwidth)
    check_threshold(rows_of(th$value , w != 0) , type_thresh , positive = TRUE)

    # components in the domain, and their linearized variables
    dec <- wattsdec_linearized(incvar , w , th , strict , bandwidth)

    # point estimates
    estimate <- dec$value

    # name of each estimate
    labels <- c("watts" , "fgt0" , "watts pov. gap ratio" , "theil(poor)")

    # linearized variables, one column per estimate
    lin <- as.matrix(dec$lin)
    lin[wf == 0 , ] <- 0
    dimnames(lin) <- list(rownames(design$variables) , labels)

    # compute variance. it is missing if the estimate cannot be computed
    valid <- colSums(!is.finite(lin * wf)) == 0 & !is.na(estimate)
    variance <- matrix(NA_real_ , length(labels) , length(labels) , dimnames = list(labels , labels))
    if (any(valid))
      variance[valid , valid] <-
        linearized_variance(lin[, valid , drop = FALSE] * wf , design)
    variance[is.nan(variance)] <- NA

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , wf , replace = identical(deff , "replace"))

    # build result object
    rval <- as.vector(estimate)
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "watts decomposition"
    if (thresh) attr(rval , "thresh") <- th$value
    class(rval) <- c("cvystat" , "svystat")
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * wf
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , w , estimate , return.if , design , wf)
    if (linearized || influence || return.if != "none")
      attr(rval , "index") <-
        if (is.null(design$full_weights)) row_numbers(design$variables)
        else as.numeric(seq_along(w))
    if (is.character(deff) || deff) attr(rval , "deff") <- deff.estimate

    rval
  }

#' @rdname svywattsdec
#' @export
svywattsdec.svyrep.design <-
  function(formula,
           design,
           type_thresh = "abs",
           abs_thresh = NULL,
           percent = .60,
           quantiles = .50,
           na.rm = FALSE,
           thresh = FALSE,
           return.replicates = FALSE ,
           linearized = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           bandwidth = "N" ,
           strict = FALSE ,
           deff = FALSE ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_bandwidth(bandwidth)
    check_relative(percent , quantiles , type_thresh)
    check_design(design , prepared = type_thresh != "abs")
    warn_experimental(strict = strict , bandwidth = bandwidth)

    # collect income data
    incvar <- income_data(formula , design)[, 1]

    # thresholds given by the user
    abs_thresh <- absolute_threshold(type_thresh , abs_thresh , design)

    # collect weights of the domain and of the full sample
    w <- as.vector(weights(design , "sampling"))
    wf <- full_sample_weights(design)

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

    # measures in the domain, with the threshold of the full sample
    ComputeWattsdec <- function(y , w , thresh) {
      watts <- CalcWatts(y , w , thresh , strict)
      fgt0 <- CalcFGT(y , w , 0 , thresh , strict)
      fgt1 <- CalcFGT(y , w , 1 , thresh , strict)
      w_pgr <- log(fgt0 / (fgt0 - fgt1))
      # theil index of the incomes of the poor, divided by their thresholds
      L_poor <- watts / fgt0 - w_pgr
      est <- c(watts , fgt0 , w_pgr , L_poor)
      est[is.nan(est)] <- NA
      est
    }
    rep.dec <-
      replicate_threshold_measure(
        incvar , w , wf , used , design , type_thresh , abs_thresh , percent , quantiles , ComputeWattsdec ,
        positive = TRUE
      )

    # point estimates and replicates
    estimate <- rep.dec$estimate
    qq <- rep.dec$replicates
    incvar[wf == 0] <- 0

    # name of each estimate
    labels <- c("watts" , "fgt0" , "watts pov. gap ratio" , "theil(poor)")

    # compute variance. it is missing if a replicate cannot be computed
    valid <- colSums(is.na(qq)) == 0 & !is.na(estimate)
    variance <- matrix(NA_real_ , length(labels) , length(labels) , dimnames = list(labels , labels))
    if (any(valid))
      variance[valid , valid] <-
        survey::svrVar(
          qq[, valid , drop = FALSE] ,
          design$scale ,
          design$rscales ,
          mse = design$mse ,
          coef = as.vector(estimate)[valid]
        )

    # linearized variables, one column per estimate
    if (linearized || return.if != "none" || is.character(deff) || deff) {
      lin <- as.matrix(wattsdec_linearized(
        incvar , w ,
        relative_threshold(incvar , wf , type_thresh , abs_thresh , percent , quantiles , design , bandwidth) ,
        strict , bandwidth
      )$lin)
      lin[wf == 0 , ] <- 0
      dimnames(lin) <- list(rownames(design$variables) , labels)
    }

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , wf , replace = identical(deff , "replace"))

    # build result object
    rval <- as.vector(estimate)
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "watts decomposition"
    if (thresh) attr(rval , "thresh") <- rep.dec$thresh
    class(rval) <- c("cvystat" , "svrepstat" , "svystat")
    if (linearized) attr(rval , "linearized") <- lin
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , w , estimate , return.if , design , wf)
    if (linearized || return.if != "none")
      attr(rval , "index") <-
        if (is.null(design$full_weights)) row_numbers(design$variables)
        else as.numeric(seq_len(nrow(lin)))

    # keep replicates
    if (return.replicates) {
      if (is.matrix(qq)) colnames(qq) <- labels
      attr(qq , "scale") <- design$scale
      attr(qq , "rscales") <- design$rscales
      attr(qq , "mse") <- design$mse
      rval <- list(mean = rval , replicates = qq)
      class(rval) <- c("cvystat" , "svrepstat" , "svystat")
    }

    # add design effect estimate
    if (is.character(deff) || deff) attr(rval , "deff") <- deff.estimate

    rval
  }

#' @rdname svywattsdec
#' @export
svywattsdec.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svywattsdec", design)
  }

# components of the decomposition and their linearized variables
wattsdec_linearized <- function(y , w , threshold , strict = FALSE , bandwidth = "N") {
  # poverty measures
  watts <-
    list(value = CalcWatts(y , w , threshold$value , strict) , lin = CalcWatts_IF(y , w , threshold , strict , bandwidth))
  fgt0 <-
    list(value = CalcFGT(y , w , 0 , threshold$value , strict) , lin = CalcFGT_IF(y , w , 0 , threshold , strict , bandwidth))
  fgt1 <-
    list(value = CalcFGT(y , w , 1 , threshold$value , strict) , lin = CalcFGT_IF(y , w , 1 , threshold , strict , bandwidth))

  # Watts Poverty Gap Ratio
  W_pgr <-
    contrastinf(quote(log(fgt0 / (fgt0 - fgt1))) , list(fgt0 = fgt0 , fgt1 = fgt1))

  # Theil inequality index of incomes among the poor
  # by residual
  L_poor <-
    contrastinf(quote(watts / fgt0 - W_pgr) ,
                list(watts = watts , fgt0 = fgt0 , W_pgr = W_pgr))

  estimates <- c(watts$value , fgt0$value , W_pgr$value , L_poor$value)
  estimates[is.nan(estimates)] <- NA

  list(value = estimates ,
       lin = cbind(watts$lin , fgt0$lin , W_pgr$lin , L_poor$lin))
}
