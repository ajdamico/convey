#' Relative median poverty gap
#'
#' Estimate the median of incomes less than the at-risk-of-poverty threshold (\code{arpt}).
#'
#'
#' @param formula a formula specifying the income variable
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param quantiles income quantile, usually .5 (median)
#' @param percent fraction of the quantile, usually .60
#' @param na.rm Should cases with missing values be dropped?
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation has no effect on the estimate.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.replicates Return the replicate estimates?
#' @param ... arguments passed on to `survey::oldsvyquantile`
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
    check_one_variable(formula)
    UseMethod("svypoormed", design)
  }

#' @rdname svypoormed
#' @export
svypoormed.survey.design <-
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
      relative_threshold(incvar , wf , "relq" , NULL , percent , quantiles , design)

    # median income of the poor of the domain, and its linearized variable
    medp <- poormed_linearized(incvar , w , arpt , design , terms.formula(formula)[[2]] , ...)

    # point estimate
    estimate <- medp$value

    # name of the estimate
    labels <- income_name(formula)

    # linearized variable
    lin <- as.matrix(medp$lin)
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
    attr(rval , "statistic") <- "poormed"
    class(rval) <- c("cvystat" , "svystat")
    attr(rval , "lin") <- drop(lin)
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * wf
    if (linearized || influence) attr(rval , "index") <- as.numeric(seq_along(w))

    rval
  }

#' @rdname svypoormed
#' @export
svypoormed.svyrep.design <-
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

    # compute point estimate and replicates
    ComputePoormed <-
      poormed_function(incvar[rows] , w[rows] != 0 , quantiles , percent)
    estimate <- ComputePoormed(wf[rows])[2]
    if (is.na(estimate) && !is.na(ComputePoormed(wf[rows])[1]))
      warn_no_poor(terms.formula(formula)[[2]])
    qq <-
      replicate_estimates(design , wf , rows , function(wi) ComputePoormed(wi)[2])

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
    attr(rval , "statistic") <- "poormed"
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

# median income of the poor of a domain and its linearized variable
poormed_linearized <- function(y , w , arpt , design , varname , ...) {
  missing.result <- list(value = NA_real_ , lin = rep(NA_real_ , length(y)))

  # if arpt is NA
  if (is.na(arpt$value)) return(missing.result)

  # if there are no poor people or all of them have zero incomes, return a missing value
  poor <- w != 0 & y <= arpt$value
  if (!any(poor) || all(y[poor] == 0)) {
    warn_no_poor(varname)
    return(missing.result)
  }

  value <- domain_quantile(y , ifelse(poor , w , 0) , design , 0.5 , ...)

  # linearize cdf of medp
  arpr <- arpr_linearized(y , w , arpt)
  ifmedp <- (w != 0) * ((y <= value) - 0.5 * arpr$value) / sum(w)

  # linearize median of poor
  list(value = value ,
       lin = (0.5 * arpr$lin - ifmedp) / kernel_density(y , w , value))
}

# function that computes the threshold and the median income of the poor of the
# domain d, for each set of weights of the full sample
poormed_function <- function(y , d , quantiles , percent) {
  qfun <- quantile_function(y)
  y.domain <- y[d]
  qfun.domain <- quantile_function(y.domain)
  function(wf) {
    thresh <- percent * qfun(wf , quantiles)
    if (is.na(thresh)) return(c(NA_real_ , NA_real_))
    poor <- !is.na(y.domain) & y.domain <= thresh
    c(thresh , qfun.domain(wf[d] * poor , 0.5))
  }
}
