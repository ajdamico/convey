#' Quintile Share Ratio
#'
#' Estimate ratio of the total income received by the highest earners to the total income received by lowest earners, defaulting to 20%.
#'
#'
#' @param formula a formula specifying the income variable
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param alpha1 order of the lower quintile
#' @param alpha2 order of the upper quintile
#' @param na.rm Should cases with missing values be dropped?
#' @param upper_quant return the lower bound of highest earners
#' @param lower_quant return the upper bound of lowest earners
#' @param upper_tot return the highest earners total
#' @param lower_tot return the lowest earners total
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
#' @author Djalma Pessoa and Anthony Damico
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
#' svyqsr( ~eqincome , design = des_eusilc, upper_tot = TRUE, lower_tot = TRUE )
#'
#' # replicate-weighted design
#' des_eusilc_rep <- as.svrepdesign( des_eusilc , type = "bootstrap" )
#' des_eusilc_rep <- convey_prep( des_eusilc_rep )
#'
#' svyqsr( ~eqincome , design = des_eusilc_rep, upper_tot = TRUE, lower_tot = TRUE )
#'
#' \dontrun{
#'
#' # linearized design using a variable with missings
#' svyqsr( ~ db090 , design = des_eusilc )
#' svyqsr( ~ db090 , design = des_eusilc , na.rm = TRUE )
#' # replicate-weighted design using a variable with missings
#' svyqsr( ~ db090 , design = des_eusilc_rep )
#' svyqsr( ~ db090 , design = des_eusilc_rep , na.rm = TRUE )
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
#' svyqsr( ~ eqincome , design = dbd_eusilc )
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @export
svyqsr <-
  function(formula, design, ...) {
    check_one_variable(formula)
    if ('alpha' %in% names(list(...)) &&
        list(...)[["alpha"]] > 0.5)
      stop("alpha= cannot be larger than 0.5 (50%)")
    UseMethod("svyqsr", design)
  }

#' @rdname svyqsr
#' @export
svyqsr.survey.design <-
  function(formula,
           design,
           alpha1 = 0.2 ,
           alpha2 = (1 - alpha1) ,
           na.rm = FALSE,
           upper_quant = FALSE,
           lower_quant = FALSE,
           upper_tot = FALSE,
           lower_tot = FALSE,
           deff = FALSE ,
           linearized = FALSE ,
           influence = FALSE ,
           ...) {
    # check the design
    check_design(design)

    # collect income data
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]

    # collect weights of the domain
    w <- as.vector(weights(design , "sampling"))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) w[is.na(incvar)] <- 0
    incvar[w == 0] <- 0

    # compute ratio and linearized variable
    qsr <- qsr_linearized(incvar , w , alpha1 , alpha2)

    # point estimate
    estimate <- qsr$value

    # name of the estimate
    labels <- income_name(formula)

    # linearized variable
    lin <- as.matrix(qsr$lin)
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
    attr(rval , "statistic") <- "qsr"
    if (upper_quant) attr(rval , "upper_quant") <- qsr$S80C$quantile
    if (lower_quant) attr(rval , "lower_quant") <- qsr$S20$quantile
    if (upper_tot) attr(rval , "upper_tot") <- qsr$S80C$value
    if (lower_tot) attr(rval , "lower_tot") <- qsr$S20$value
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

#' @rdname svyqsr
#' @export
svyqsr.svyrep.design <-
  function(formula,
           design,
           alpha1 = 0.2 ,
           alpha2 = (1 - alpha1) ,
           na.rm = FALSE,
           upper_quant = FALSE,
           lower_quant = FALSE,
           upper_tot = FALSE,
           lower_tot = FALSE,
           deff = FALSE ,
           linearized = FALSE ,
           return.replicates = FALSE ,
           ...) {
    # check the design
    check_design(design)

    # collect income data
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]

    # collect weights of the domain
    w <- as.vector(weights(design , "sampling"))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) w[is.na(incvar)] <- 0
    incvar[w == 0] <- 0

    # rows used by the replicates
    rows <- which(w != 0)
    y <- incvar[rows]

    # quantiles, totals and their ratio
    qfun <- quantile_function(y)
    ComputeQsr <- function(w) {
      quant_inf <- qfun(w , alpha1)
      quant_sup <- qfun(w , alpha2)
      S80 <- sum((y > quant_sup) * y * w)
      S20 <- sum((y <= quant_inf) * y * w)
      c(quant_sup , quant_inf , S80 , S20 , S80 / S20)
    }

    # compute point estimate and replicates
    est <- ComputeQsr(w[rows])
    if (!is.na(est[4]) && est[4] == 0) stop_zero_share(alpha1)
    qq <-
      replicate_estimates(design , w , rows , function(wi) ComputeQsr(wi)[5])

    # point estimate and replicates
    estimate <- est[5]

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
      lin <- as.matrix(qsr_linearized(incvar , w , alpha1 , alpha2)$lin)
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
    attr(rval , "statistic") <- "qsr"
    if (upper_quant) attr(rval , "upper_quant") <- est[1]
    if (lower_quant) attr(rval , "lower_quant") <- est[2]
    if (upper_tot) attr(rval , "upper_tot") <- est[3]
    if (lower_tot) attr(rval , "lower_tot") <- est[4]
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

#' @rdname svyqsr
#' @export
svyqsr.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svyqsr", design)
  }

stop_zero_share <- function(alpha1)
  stop(
    paste0(
      "division by zero. the alpha1=" ,
      alpha1 ,
      " percentile cannot be zero or svyqsr would return Inf"
    )
  )

# ratio of the upper and lower totals, and its linearized variable
qsr_linearized <- function(y , w , alpha1 , alpha2) {
  S20 <- isq_linearized(y , w , alpha1)
  S80C <- isq_linearized(y , w , alpha2 , upper = TRUE)

  if (is.na(S20$value))
    return(list(value = NA_real_ , lin = rep(NA_real_ , length(y)) , S20 = S20 , S80C = S80C))

  # test division by zero
  if (S20$value == 0) stop_zero_share(alpha1)

  # linearized variable of the ratio
  QSR <-
    contrastinf(quote(S80C / S20) , list(S20 = S20[1:2] , S80C = S80C[1:2]))
  list(value = QSR$value , lin = QSR$lin , S20 = S20 , S80C = S80C)
}
