#' FGT indices decomposition
#'
#' Estimate the Foster et al. (1984) poverty class and its components
#'
#' @param formula a formula specifying the income variable
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param type_thresh type of poverty threshold. If "abs" the threshold is fixed and given the value
#' of abs_thresh; if "relq" it is given by percent times the quantile; if "relm" it is percent times the mean.
#' @param abs_thresh poverty threshold if type_thresh is "abs". Either one value for everyone, or one value for each row of the design: a formula with a variable of the design, such as \code{abs_thresh = ~ z}, or a numeric vector. Use the formula when the thresholds vary by row, because the variable follows the rows of the design in domains. With \code{na.rm = TRUE}, rows with a missing threshold are dropped.
#' @param g If g=2 estimates the average squared normalised poverty gap. This function is defined for g >= 2 only,
#' @param percent the multiple of the the quantile or mean used in the poverty threshold definition
#' @param quantiles the quantile used used in the poverty threshold definition
#' @param thresh return the poverty threshold value
#' @param na.rm Should cases with missing values be dropped?
#' @param return.replicates Return the replicate estimates?
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation has no effect on the estimate.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param ... additional arguments. Currently not used.
#'
#'
#' @details you must run the \code{\link{convey_prep}} function on your survey design object immediately after creating it with the \code{svydesign} or \code{svrepdesign} function or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration.
#'
#' @return Object of class "\code{cvydstat}", with estimates for the FGT(g), FGT(0), FGT(1), income gap ratio and GEI(income gaps; epsilon = g) with a "\code{var}" attribute giving the variance-covariance matrix.
#' A "\code{statistic}" attribute giving the name of the statistic.
#'
#' @author Guilherme Jacob, Djalma Pessoa and Anthony Damico
#'
#' @seealso \code{\link{svyfgt},\link{svyfgt},\link{svyfgt}}
#'
#' @references Oihana Aristondo, Cassilda Lasso De La vega and Ana Urrutia (2010).
#' A new multiplicative decomposition for the Foster-Greer-Thorbecke poverty indices.
#' \emph{Bulletin of Economic Research}, Vol.62, No.3, pp. 259-267.
#' University of Wisconsin. <doi:10.1111/j.1467-8586.2009.00320.x>
#'
#' James Foster, Joel Greer and Erik Thorbecke (1984). A class of decomposable poverty measures.
#' \emph{Econometrica}, Vol.52, No.3, pp. 761-766.
#'
#' Guillaume Osier (2009). Variance estimation for complex indicators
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
    if ('type_thresh' %in% names(list(...)) &&
        !(list(...)[["type_thresh"]] %in% c('relq' , 'abs' , 'relm')))
      stop('type_thresh= must be "relq" "relm" or "abs".  see ?svyfgt for more detail.')

    if (!('g' %in% names(list(...))))
      stop("g= parameter must be specified")

    if (!is.na(list(...)[["g"]]) &&
        !(list(...)[["g"]] >= 2))
      stop("this decomposition is defined for g >= 2 only.")

    check_one_variable(formula)

    if ('deff' %in% names(list(...)) &&
        list(...)[["deff"]])
      stop("deff= not implemented.")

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
           ...) {
    # check the design
    check_design(design , full = type_thresh != "abs")

    # collect income data
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]

    # thresholds given by the user
    abs_thresh <- absolute_threshold(type_thresh , abs_thresh , design)

    # collect weights of the domain and of the full sample
    w <- as.vector(weights(design , "sampling"))
    wf <- design$full_weights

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
      relative_threshold(incvar , wf , type_thresh , abs_thresh , percent , quantiles , design)

    # components in the domain, and their linearized variables
    dec <- fgtdec_linearized(incvar , w , g , th)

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
        survey::svyrecvar(
          lin[, valid , drop = FALSE] * wf ,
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
    attr(rval , "statistic") <- paste0("fgt", g , " decomposition")
    if (thresh) attr(rval , "thresh") <- th$value
    class(rval) <- c("cvystat" , "svystat" , "svrepstat")
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * wf
    if (linearized || influence) attr(rval , "index") <- as.numeric(seq_along(w))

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
           linearized = FALSE ,
           return.replicates = FALSE ,
           ...) {
    # check the design
    check_design(design , full = type_thresh != "abs")

    # collect income data
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]

    # thresholds given by the user
    abs_thresh <- absolute_threshold(type_thresh , abs_thresh , design)

    # collect weights of the domain and of the full sample
    w <- as.vector(weights(design , "sampling"))
    wf <- design$full_weights[design$full_index]

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) {
      missings <- is.na(incvar)
      if (length(abs_thresh) > 1) missings <- missings | is.na(abs_thresh)
      w[missings] <- 0
      wf[missings] <- 0
    }
    incvar[wf == 0] <- 0

    # components in the domain, with the threshold of the full sample
    ComputeFgtdec <- function(y , w , thresh) {
      fgt0 <- CalcFGT(y , w , 0 , thresh)
      fgt1 <- CalcFGT(y , w , 1 , thresh)
      fgtg <- CalcFGT(y , w , g , thresh)
      c(fgtg , fgt0 , fgt1 , fgt1 / fgt0 , CalcGEI_gaps(y , w , g , thresh))
    }
    rep.dec <-
      replicate_threshold_measure(
        incvar , w , wf , design , type_thresh , abs_thresh , percent , quantiles , ComputeFgtdec
      )

    # point estimates and replicates
    estimate <- rep.dec$estimate
    qq <- rep.dec$replicates

    # name of each estimate
    labels <- fgtdec_labels(g)

    # compute variance. it is missing if a replicate cannot be computed
    variance <- matrix(NA_real_ , length(labels) , length(labels) , dimnames = list(labels , labels))
    if (!anyNA(qq))
      variance[] <-
        survey::svrVar(
          qq ,
          design$scale ,
          design$rscales ,
          mse = design$mse ,
          coef = as.vector(estimate)
        )

    # linearized variables, one column per estimate
    if (linearized) {
      lin <- as.matrix(fgtdec_linearized(
        incvar , w , g ,
        relative_threshold(incvar , wf , type_thresh , abs_thresh , percent , quantiles , design)
      )$lin)
      lin[wf == 0 , ] <- 0
      dimnames(lin) <- list(rownames(design$variables) , labels)
    }

    # build result object
    rval <- as.vector(estimate)
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- paste0("fgt", g , " decomposition")
    if (thresh) attr(rval , "thresh") <- rep.dec$thresh
    class(rval) <- c("cvystat" , "svrepstat" , "svystat")
    if (linearized) attr(rval , "linearized") <- lin
    if (linearized) attr(rval , "index") <- as.numeric(design$full_index)

    # keep replicates
    if (return.replicates) {
      if (is.matrix(qq)) colnames(qq) <- labels
      attr(qq , "scale") <- design$scale
      attr(qq , "rscales") <- design$rscales
      attr(qq , "mse") <- design$mse
      rval <- list(mean = rval , replicates = qq)
      class(rval) <- c("cvystat" , "svrepstat" , "svystat")
    }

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

# generalized entropy index of the poverty gaps of the poor, for epsilon >= 2
CalcGEI_gaps <- function(y , w , epsilon , thresh) {
  if (anyNA(y) || anyNA(thresh)) return(NA_real_)
  poor <- which(y < thresh)
  gap <- 1 - y[poor] / rows_of(thresh , poor)
  w <- w[poor]
  (sum(w) ^ (epsilon - 1) * sum(w * gap) ^ (-epsilon) *
      sum(w * gap ^ epsilon) - 1) / (epsilon * (epsilon - 1))
}

# components of the decomposition and their linearized variables
fgtdec_linearized <- function(y , w , g , threshold) {
  # poverty measures
  fgt0 <-
    list(value = CalcFGT(y , w , 0 , threshold$value) , lin = CalcFGT_IF(y , w , 0 , threshold))
  fgt1 <-
    list(value = CalcFGT(y , w , 1 , threshold$value) , lin = CalcFGT_IF(y , w , 1 , threshold))
  fgtg <-
    list(value = CalcFGT(y , w , g , threshold$value) , lin = CalcFGT_IF(y , w , g , threshold))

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
