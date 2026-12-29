#' Quintile Share Ratio
#'
#' Estimate the ratio of the total income received by the highest earners to the total income received by the lowest earners. By default, these are the 20\% with the highest incomes and the 20\% with the lowest.
#'
#'
#' @param formula a formula specifying the income variable, or several, such as \code{~ y1 + y2} (see the section \emph{Several variables})
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param alpha1 order of the quantile that limits the group with the lowest incomes, between 0 and 1. The default is 0.2, the first quintile.
#' @param alpha2 order of the quantile that limits the group with the highest incomes. It cannot be smaller than \code{alpha1}. The default is \code{1 - alpha1}.
#' @param na.rm Should cases with missing values be dropped?
#' @param upper_quant return the lower bound of highest earners
#' @param lower_quant return the upper bound of lowest earners
#' @param upper_tot return the highest earners total
#' @param lower_tot return the lowest earners total
#' @param deff Return the design effect (see \code{survey::svymean})
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation is outside the domain.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.if Which form of the linearized variable should be returned? \code{"none"}, \code{"linearized"}, \code{"influence"}, \code{"hampel"} (the influence function) or \code{"rif"} (the recentered influence function). See the section \emph{Linearized variables and influence functions}.
#' @param bandwidth bandwidth of the estimated densities: \code{"N"} (the default), \code{"n"} or \code{"robust"}, which are the rules of \code{\link{h_fun}}, or a positive number, in the unit of the incomes. The rule \code{"robust"} is meant for incomes with a heavy upper tail. Only the default was matched with published results; the other options are experimental, and give a warning. It changes the standard errors of linearized designs, not the estimates.
#' @param return.replicates Return the replicate estimates?
#' @param ... future expansion
#'
#' @details this measure uses only the rows of the domain, so it works on any design. The \code{\link{convey_prep}} function is needed only for the covariances between domains (see \code{\link{svyby.convey.design}}). If you use it, run it immediately after creating the design with \code{svydesign} or \code{svrepdesign} or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration.
#'
#' The ratio has no clear meaning if negative incomes make one of the two totals negative, and there is no warning. The function stops if the total of the lower group is zero.
#'
#' @section Formulas:
#' Let \eqn{\hat{S}_L} be the total income of the people with incomes up to the quantile of order \code{alpha1}, \eqn{\hat{S}_U} the total income of the people above the quantile of order \code{alpha2}, and \eqn{z_k^{L}} and \eqn{z_k^{U}} their linearized variables, all given in \code{\link{svyisq}}. The estimator is
#' \deqn{\hat{R} = \frac{\hat{S}_U}{\hat{S}_L}}
#' and its linearized variable is
#' \deqn{z_k = \frac{z_k^{U} - \hat{R} z_k^{L}}{\hat{S}_L}}
#'
#' @inheritSection linearized_variables Linearized variables and influence functions
#' @inheritSection linearized_variables Several variables
#' @inheritSection linearized_variables Incomes with many equal values
#'
#' @return Object of class \code{cvystat}, and also \code{svystat} or, in replicate-weighted designs, \code{svrepstat}: the estimates, with the attributes \code{var}, their variance or, if there are several, their covariance matrix, and \code{statistic}, the name of the measure. The functions \code{coef}, \code{SE}, \code{vcov} and \code{confint} work on it. With \code{return.replicates = TRUE}, the result of a replicate-weighted design is a list with this object, \code{mean}, and the estimates of the replicates, \code{replicates}.
#'
#' @author Djalma Pessoa and Anthony Damico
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
#' # linearized design using a variable with missings, without the people who have none of it
#' des_eusilc_py <- subset( des_eusilc , py010n > 0 | is.na( py010n ) )
#' svyqsr( ~ py010n , design = des_eusilc_py )
#' svyqsr( ~ py010n , design = des_eusilc_py , na.rm = TRUE )
#' # replicate-weighted design using a variable with missings
#' des_eusilc_rep_py <- subset( des_eusilc_rep , py010n > 0 | is.na( py010n ) )
#' svyqsr( ~ py010n , design = des_eusilc_rep_py )
#' svyqsr( ~ py010n , design = des_eusilc_rep_py , na.rm = TRUE )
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
    check_variables(formula)
    if ('alpha' %in% names(list(...)))
      stop("svyqsr has no argument alpha=. use alpha1= for the lower group and alpha2= for the upper group.")
    UseMethod("svyqsr", design)
  }

#' @rdname svyqsr
#' @export
svyqsr.survey.design <-
  function(formula ,
           design ,
           alpha1 = 0.2 ,
           alpha2 = (1 - alpha1) ,
           na.rm = FALSE ,
           upper_quant = FALSE ,
           lower_quant = FALSE ,
           upper_tot = FALSE ,
           lower_tot = FALSE ,
           deff = FALSE ,
           linearized = FALSE ,
           influence = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           bandwidth = "N" ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_bandwidth(bandwidth)
    check_qsr_orders(alpha1 , alpha2)
    check_design(design)
    warn_experimental(bandwidth = bandwidth)

    # collect income data, with one column for each variable
    incvar <- income_data(formula , design)

    # name of each estimate
    labels <- income_names(formula)

    # collect weights of the domain, with one column for each variable
    w <- matrix(weights(design , "sampling") , nrow(incvar) , length(labels))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) w[is.na(incvar)] <- 0
    incvar[w == 0] <- 0

    # point estimates and linearized variables
    estimate <- rep(NA_real_ , length(labels))
    lin <- matrix(0 , nrow(incvar) , length(labels) , dimnames = list(rownames(design$variables) , labels))
    # quantiles and totals of the two groups, one row for each variable
    parts <- matrix(NA_real_ , length(labels) , 4)
    for (v in seq_along(labels)) {
      qsr <- qsr_linearized(incvar[, v] , w[, v] , alpha1 , alpha2 , bandwidth)
      estimate[v] <- qsr$value
      parts[v , ] <- c(qsr$S80C$quantile , qsr$S20$quantile , qsr$S80C$value , qsr$S20$value)
      lin[, v] <- qsr$lin
    }
    lin[w == 0] <- 0

    # compute variance. it is missing if the estimate cannot be computed
    valid <- colSums(!is.finite(lin * w)) == 0 & !is.na(estimate)
    variance <- matrix(NA_real_ , length(labels) , length(labels) , dimnames = list(labels , labels))
    if (any(valid))
      variance[valid , valid] <-
        linearized_variance((lin * w)[, valid , drop = FALSE] , design)
    variance[is.nan(variance)] <- NA

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , w , replace = identical(deff , "replace"))

    # build result object
    rval <- estimate
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "qsr"
    if (upper_quant) attr(rval , "upper_quant") <- name_values(parts[, 1] , labels)
    if (lower_quant) attr(rval , "lower_quant") <- name_values(parts[, 2] , labels)
    if (upper_tot) attr(rval , "upper_tot") <- name_values(parts[, 3] , labels)
    if (lower_tot) attr(rval , "lower_tot") <- name_values(parts[, 4] , labels)
    class(rval) <- c("cvystat" , "svystat")
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * w
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , w , estimate , return.if , design)
    if (linearized || influence || return.if != "none")
      attr(rval , "index") <-
        if (is.null(design$full_weights)) row_numbers(design$variables)
        else as.numeric(seq_len(nrow(lin)))
    if (is.character(deff) || deff) attr(rval , "deff") <- deff.estimate

    rval
  }

#' @rdname svyqsr
#' @export
svyqsr.svyrep.design <-
  function(formula ,
           design ,
           alpha1 = 0.2 ,
           alpha2 = (1 - alpha1) ,
           na.rm = FALSE ,
           upper_quant = FALSE ,
           lower_quant = FALSE ,
           upper_tot = FALSE ,
           lower_tot = FALSE ,
           deff = FALSE ,
           linearized = FALSE ,
           return.replicates = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           bandwidth = "N" ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_bandwidth(bandwidth)
    check_qsr_orders(alpha1 , alpha2)
    check_design(design)
    warn_experimental(bandwidth = bandwidth)

    # collect income data, with one column for each variable
    incvar <- income_data(formula , design)

    # name of each estimate
    labels <- income_names(formula)

    # collect weights of the domain, with one column for each variable
    w <- matrix(weights(design , "sampling") , nrow(incvar) , length(labels))

    # treat missing values: rows with a weight of zero do not count
    missings <- na.rm & is.na(incvar)
    w[missings] <- 0

    # rows used by the estimate or by a replicate
    used <- replicate_rows(design , w , missings)

    # point estimates and replicates
    estimate <- rep(NA_real_ , length(labels))
    qq <- list()
    # quantiles and totals of the two groups, one row for each variable
    parts <- matrix(NA_real_ , length(labels) , 4)
    for (v in seq_along(labels)) {
      rows <- which(used[, v])
      y <- incvar[rows , v]

      # quantiles, totals and their ratio
      qfun <- quantile_function(y)
      ComputeQsr <- function(w) {
        quants <- qfun(w , c(alpha1 , alpha2))
        quant_inf <- quants[1]
        quant_sup <- quants[2]
        S80 <- weighted_total((y > quant_sup) * y , w)
        S20 <- weighted_total((y <= quant_inf) * y , w)
        c(quant_sup , quant_inf , S80 , S20 , S80 / S20)
      }

      # it is missing if nobody is in the domain
      est <- if (any(w[rows , v] != 0)) ComputeQsr(w[rows , v]) else rep(NA_real_ , 5)
      if (!is.na(est[4]) && est[4] == 0) stop_zero_share(alpha1)
      estimate[v] <- est[5]
      parts[v , ] <- est[1:4]
      qq[[v]] <-
        replicate_estimates(design , w[, v] , rows , function(wi) ComputeQsr(wi)[5])
    }
    qq <- do.call(cbind , qq)
    incvar[w == 0] <- 0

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
          coef = estimate[valid]
        )

    # linearized variables
    if (linearized || return.if != "none" || is.character(deff) || deff) {
      lin <- matrix(0 , nrow(incvar) , length(labels) , dimnames = list(rownames(design$variables) , labels))
      for (v in seq_along(labels))
        lin[, v] <- qsr_linearized(incvar[, v] , w[, v] , alpha1 , alpha2 , bandwidth)$lin
      lin[w == 0] <- 0
    }

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , w , replace = identical(deff , "replace"))

    # build result object
    rval <- estimate
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "qsr"
    if (upper_quant) attr(rval , "upper_quant") <- name_values(parts[, 1] , labels)
    if (lower_quant) attr(rval , "lower_quant") <- name_values(parts[, 2] , labels)
    if (upper_tot) attr(rval , "upper_tot") <- name_values(parts[, 3] , labels)
    if (lower_tot) attr(rval , "lower_tot") <- name_values(parts[, 4] , labels)
    class(rval) <- c("cvystat" , "svrepstat")
    if (linearized) attr(rval , "linearized") <- lin
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , w , estimate , return.if , design)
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

#' @rdname svyqsr
#' @export
svyqsr.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svyqsr", design)
  }

# the two groups cannot overlap
check_qsr_orders <- function(alpha1 , alpha2) {
  is_order <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && x > 0 && x < 1
  if (!is_order(alpha1) || !is_order(alpha2) || alpha1 > alpha2)
    stop(
      "alpha1= and alpha2= must be numbers between 0 and 1, and alpha1= cannot be larger than alpha2=." ,
      call. = FALSE
    )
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
qsr_linearized <- function(y , w , alpha1 , alpha2 , bandwidth = "N") {
  S20 <- isq_linearized(y , w , alpha1 , bandwidth = bandwidth)
  S80C <- isq_linearized(y , w , alpha2 , upper = TRUE , bandwidth = bandwidth)

  if (is.na(S20$value))
    return(list(value = NA_real_ , lin = rep(NA_real_ , length(y)) , S20 = S20 , S80C = S80C))

  # test division by zero
  if (S20$value == 0) stop_zero_share(alpha1)

  # linearized variable of the ratio
  QSR <-
    contrastinf(quote(S80C / S20) , list(S20 = S20[1:2] , S80C = S80C[1:2]))
  list(value = QSR$value , lin = QSR$lin , S20 = S20 , S80C = S80C)
}
