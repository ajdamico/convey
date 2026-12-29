#' FGT indices decomposition
#'
#' Estimate the Foster et al. (1984) poverty class and its components
#'
#' @param formula a formula specifying the income variable
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param type_thresh type of poverty threshold. If "abs" the threshold is fixed and given the value
#' of abs_thresh; if "relq" it is given by percent times the quantile; if "relm" it is percent times the mean.
#' @param abs_thresh poverty threshold if type_thresh is "abs". Either one value for everyone, or one value for each row of the design: a formula with a variable of the design, such as \code{abs_thresh = ~ z}, or a numeric vector. Use the formula when the thresholds vary by row, because the variable follows the rows of the design in domains. With \code{na.rm = TRUE}, rows with a missing threshold are dropped.
#' @param g If g=2 estimates the average squared normalised poverty gap. The function is defined for \code{g >= 2}, which does not have to be an integer.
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
#' The function stops if the threshold is zero or negative, because the measure divides by it.
#'
#' @section Formulas:
#' Let \eqn{\hat{P}_g}, \eqn{\hat{P}_0} and \eqn{\hat{P}_1} be the FGT measures with parameters \eqn{g} (the argument \code{g}), 0 and 1, given with their linearized variables in \code{\link{svyfgt}}. The other two components are the income gap ratio, \eqn{\hat{I}}, and the generalized entropy index of the income gaps of the poor, \eqn{\hat{E}_g}:
#' \deqn{\hat{I} = \frac{\hat{P}_1}{\hat{P}_0}}
#' \deqn{\hat{E}_g = \frac{1}{g^2 - g} \left( \frac{\hat{P}_g}{\hat{P}_0 \hat{I}^g} - 1 \right)}
#' so that \eqn{\hat{P}_g = \hat{P}_0 \hat{I}^g [ 1 + ( g^2 - g ) \hat{E}_g ]}. Both are functions of the three measures, so their linearized variables are the sums of the ones of the measures, \eqn{z_k^{(0)}}, \eqn{z_k^{(1)}} and \eqn{z_k^{(g)}}, times the partial derivatives. For the income gap ratio, it is
#' \deqn{z_k = \frac{z_k^{(1)} - \hat{I} z_k^{(0)}}{\hat{P}_0}}
#'
#' People with incomes equal to the threshold are poor in all the components, unless \code{strict = TRUE}.
#'
#' @inheritSection linearized_variables Linearized variables and influence functions
#' @inheritSection linearized_variables Incomes with many equal values
#'
#' @section Comparison with published results:
#' The income gap ratio (\code{igr}) and the inequality among the poor (\code{gei(poor;epsilon=2)}) were computed from the FGT indices in Table 1 of Aristondo, Lasso De La Vega and Urrutia (2010), with the formulas above. They are equal to the components in that table for the four years, within the rounding. So is the inequality for \code{g = 3}.
#'
#' That table has no standard errors. It has bootstrap confidence intervals of the FGT indices, which cannot be compared without the microdata. The standard errors were verified in two ways. First, the estimates and the standard errors of the five components are equal to the ones computed from \code{\link{svyfgt}}, with \code{g} equal to 0, 1 and 2, and the delta method on its linearized variables. This was done with absolute lines and with lines relative to the median and to the mean, in the full sample and in a domain. Second, in a simulation with 5,000 samples of 2,000 people and a line relative to the median, in the full sample and in a domain with a third of the people, the mean of the estimated variances of the components was between 6\% below and 4\% above the variance of the estimates.
#'
#' @return Object of class \code{cvystat}, and also \code{svystat} or, in replicate-weighted designs, \code{svrepstat}: the estimates of FGT(g), FGT(0), FGT(1), the income gap ratio and GEI(income gaps; epsilon = g), with the attributes \code{var}, their covariance matrix, and \code{statistic}, the name of the measure. The functions \code{coef}, \code{SE}, \code{vcov} and \code{confint} work on it. With \code{return.replicates = TRUE}, the result of a replicate-weighted design is a list with this object, \code{mean}, and the estimates of the replicates, \code{replicates}.
#'
#' @author Guilherme Jacob, Djalma Pessoa and Anthony Damico
#'
#' @seealso \code{\link{svyfgt}}
#'
#' @references Oihana Aristondo, Casilda Lasso de la Vega and Ana Urrutia (2010).
#' A new multiplicative decomposition for the Foster-Greer-Thorbecke poverty indices.
#' \emph{Bulletin of Economic Research}, Vol.62, No.3, pp. 259-267.
#' DOI \doi{10.1111/j.1467-8586.2009.00320.x}.
#'
#' James Foster, Joel Greer and Erik Thorbecke (1984). A class of decomposable poverty measures.
#' \emph{Econometrica}, Vol.52, No.3, pp. 761-766.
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
#' # absolute poverty threshold
#' svyfgtdec(~eqincome, des_eusilc, g=2, abs_thresh=10000)
#' # poverty threshold equal to arpt
#' svyfgtdec(~eqincome, des_eusilc, g=2, type_thresh= "relq" , thresh = TRUE)
#' # poverty threshold equal to 0.6 times the mean
#' svyfgtdec(~eqincome, des_eusilc, g=2, type_thresh= "relm" , thresh = TRUE)
#'
#' # using svrep.design:
#' # absolute poverty threshold
#' svyfgtdec(~eqincome, des_eusilc_rep, g=2, abs_thresh=10000)
#' # poverty threshold equal to arpt
#' svyfgtdec(~eqincome, des_eusilc_rep, g=2, type_thresh= "relq" , thresh = TRUE)
#' # poverty threshold equal to 0.6 times the mean
#' svyfgtdec(~eqincome, des_eusilc_rep, g=2, type_thresh= "relm" , thresh = TRUE)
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
#'
#' # absolute poverty threshold
#' svyfgtdec(~eqincome, dbd_eusilc, g=2, abs_thresh=10000)
#' # poverty threshold equal to arpt
#' svyfgtdec(~eqincome, dbd_eusilc, g=2, type_thresh= "relq" , thresh = TRUE)
#' # poverty threshold equal to 0.6 times the mean
#' svyfgtdec(~eqincome, dbd_eusilc, g=2, type_thresh= "relm" , thresh = TRUE)
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @export
svyfgtdec <-
  function(formula, design, ...) {
    dots <- name_arguments(list(...) , c("g" , "type_thresh"))

    if ('type_thresh' %in% names(dots) &&
        !(dots[["type_thresh"]] %in% c('relq' , 'abs' , 'relm')))
      stop('type_thresh= must be "relq" "relm" or "abs".  see ?svyfgt for more detail.')

    if (!('g' %in% names(dots)))
      stop("g= parameter must be specified")

    check_one_number(dots[["g"]] , "g")
    if (is.na(dots[["g"]]) || dots[["g"]] < 2)
      stop("this decomposition is defined for g >= 2 only.")

    check_one_variable(formula)

    UseMethod("svyfgtdec", design)

  }

#' @rdname svyfgtdec
#' @export
svyfgtdec.survey.design <-
  function(formula,
           design,
           g,
           type_thresh = "abs",
           abs_thresh = NULL,
           percent = .60,
           quantiles = .50,
           na.rm = FALSE,
           thresh = FALSE,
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

    # threshold, from the full sample
    th <-
      relative_threshold(incvar , wf , type_thresh , abs_thresh , percent , quantiles , design , bandwidth)
    check_threshold(rows_of(th$value , w != 0) , type_thresh , positive = TRUE)

    # components in the domain, and their linearized variables
    dec <- fgtdec_linearized(incvar , w , g , th , strict , bandwidth)

    # point estimates
    estimate <- dec$value

    # name of each estimate
    labels <- fgtdec_labels(g)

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
    attr(rval , "statistic") <- paste0("fgt", g , " decomposition")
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

#' @rdname svyfgtdec
#' @export
svyfgtdec.svyrep.design <-
  function(formula,
           design,
           g,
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

    # components in the domain, with the threshold of the full sample
    ComputeFgtdec <- function(y , w , thresh) {
      fgt0 <- CalcFGT(y , w , 0 , thresh , strict)
      fgt1 <- CalcFGT(y , w , 1 , thresh , strict)
      fgtg <- CalcFGT(y , w , g , thresh , strict)
      c(fgtg , fgt0 , fgt1 , fgt1 / fgt0 , CalcGEI_gaps(y , w , g , thresh , strict))
    }
    rep.dec <-
      replicate_threshold_measure(
        incvar , w , wf , used , design , type_thresh , abs_thresh , percent , quantiles , ComputeFgtdec ,
        positive = TRUE
      )

    # point estimates and replicates
    estimate <- rep.dec$estimate
    qq <- rep.dec$replicates
    incvar[wf == 0] <- 0

    # name of each estimate
    labels <- fgtdec_labels(g)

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
      lin <- as.matrix(fgtdec_linearized(
        incvar , w , g ,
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
    attr(rval , "statistic") <- paste0("fgt", g , " decomposition")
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

#' @rdname svyfgtdec
#' @export
svyfgtdec.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svyfgtdec", design)
  }

fgtdec_labels <- function(g)
  c(paste0("fgt", g) ,
    "fgt0" ,
    "fgt1" ,
    "igr" ,
    paste0("gei(poor;epsilon=", g, ")"))

# generalized entropy index of the poverty gaps of the poor, for epsilon >= 2. the poor
# are the same as in the other components, or the components would not add up.
CalcGEI_gaps <- function(y , w , epsilon , thresh , strict = FALSE) {
  if ((anyNA(y) || anyNA(thresh)) && anyNA((y + thresh)[w != 0])) return(NA_real_)
  poor <- which(is_poor(y , thresh , strict))
  gap <- 1 - y[poor] / rows_of(thresh , poor)
  w <- w[poor]
  (sum(w) ^ (epsilon - 1) * sum(w * gap) ^ (-epsilon) *
      sum(w * gap ^ epsilon) - 1) / (epsilon * (epsilon - 1))
}

# components of the decomposition and their linearized variables
fgtdec_linearized <- function(y , w , g , threshold , strict = FALSE , bandwidth = "N") {
  # poverty measures
  fgt0 <-
    list(value = CalcFGT(y , w , 0 , threshold$value , strict) , lin = CalcFGT_IF(y , w , 0 , threshold , strict , bandwidth))
  fgt1 <-
    list(value = CalcFGT(y , w , 1 , threshold$value , strict) , lin = CalcFGT_IF(y , w , 1 , threshold , strict , bandwidth))
  fgtg <-
    list(value = CalcFGT(y , w , g , threshold$value , strict) , lin = CalcFGT_IF(y , w , g , threshold , strict , bandwidth))

  # income gap ratio
  igr <-
    contrastinf(quote(fgt1 / fgt0) , list(fgt0 = fgt0 , fgt1 = fgt1))

  # generalized entropy index of poverty gaps
  # by residual
  gei_poor <-
    contrastinf(quote((fgtg / (fgt0 * igr ^ g) - 1) / (g ^ 2 - g)) ,
                list(
                  fgtg = fgtg ,
                  fgt0 = fgt0 ,
                  igr = igr ,
                  g = list(value = g , lin = rep(0 , length(y)))
                ))

  list(
    value = c(fgtg$value , fgt0$value , fgt1$value , igr$value , gei_poor$value) ,
    lin = cbind(fgtg$lin , fgt0$lin , fgt1$lin , igr$lin , gei_poor$lin)
  )
}
