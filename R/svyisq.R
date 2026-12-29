#' Total below or above a quantile
#'
#' Estimate the total of a variable among the people up to a quantile or, with \code{upper = TRUE}, above it.
#'
#' @param formula a formula specifying the income variable, or several, such as \code{~ y1 + y2} (see the section \emph{Several variables})
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param alpha the order of the quantile
#' @param upper return the total in the upper tail. Defaults to \code{FALSE}.
#' @param quantile return the upper bound of the lower tail
#' @param na.rm Should cases with missing values be dropped?
#' @param deff Return the design effect (see \code{survey::svymean})
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation is outside the domain.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.if Which form of the linearized variable should be returned? \code{"none"}, \code{"linearized"}, \code{"influence"}, \code{"hampel"} (the influence function) or \code{"rif"} (the recentered influence function). See the section \emph{Linearized variables and influence functions}.
#' @param bandwidth bandwidth of the estimated densities: \code{"N"} (the default), \code{"n"} or \code{"robust"}, which are the rules of \code{\link{h_fun}}, or a positive number, in the unit of the incomes. The rule \code{"robust"} is meant for incomes with a heavy upper tail. Only the default was matched with published results; the other options are experimental, and give a warning. It changes the standard errors of linearized designs, not the estimates.
#' @param return.replicates Return the replicate estimates?
#' @param ... future expansion. not used.
#'
#' @section Formulas:
#' Let \eqn{y_k} be the income of person \eqn{k}, \eqn{w_k} the sampling weight, which is zero outside the domain, \eqn{\hat{Y} = \sum_k w_k y_k} the estimated total income, \eqn{\alpha} the argument \code{alpha}, \eqn{\hat{q}_{\alpha}} the quantile of order \eqn{\alpha}, \eqn{z_k^{q}} its linearized variable (both in \code{\link{svyiqalpha}}), and \eqn{A_k} an indicator that is 1 if \eqn{y_k \leq \hat{q}_{\alpha}} and 0 otherwise. The estimator of the total income of the lower tail is
#' \deqn{\hat{S} = \sum_k w_k y_k A_k}
#' and its linearized variable, in the domain, is
#' \deqn{z_k = y_k A_k + \hat{S}' z_k^{q}}
#' where \eqn{\hat{S}'} is a kernel estimate of the derivative of the total with respect to the quantile, with the bandwidth \eqn{h} of \code{\link{h_fun}}:
#' \deqn{\hat{S}' = \frac{1}{h \sqrt{2 \pi}} \sum_k w_k y_k \exp \left( - \frac{( \hat{q}_{\alpha} - y_k )^2}{2 h^2} \right)}
#'
#' With \code{upper = TRUE}, the estimate is \eqn{\hat{Y} - \hat{S}} and the linearized variable is \eqn{y_k - z_k}. Incomes equal to the quantile are in the lower tail.
#'
#' @inheritSection linearized_variables Linearized variables and influence functions
#' @inheritSection linearized_variables Several variables
#' @inheritSection linearized_variables Incomes with many equal values
#'
#' @section Comparison with published results:
#' Divided by the total income, the results reproduce the shares of the bottom 20\% and of the top 5\% in the household income of the United States in 2022, and their margins of error, in Table A-3 of the report P60-279 of the U.S. Census Bureau: 3.0\% (0.05) and 23.5\% (0.40). For the top 20\%, the margin of error is the same (0.34) and the share is 52.2\%, against 52.1\% in the table. These margins of error come from replicate weights.
#'
#' For linearized designs, the linearized variable is the one of Osier (2009, appendix, section 4.2).
#'
#' @return Object of class \code{cvystat}, and also \code{svystat} or, in replicate-weighted designs, \code{svrepstat}: the estimates, with the attributes \code{var}, their variance or, if there are several, their covariance matrix, and \code{statistic}, the name of the measure. The functions \code{coef}, \code{SE}, \code{vcov} and \code{confint} work on it. With \code{return.replicates = TRUE}, the result of a replicate-weighted design is a list with this object, \code{mean}, and the estimates of the replicates, \code{replicates}.
#'
#' @details this measure uses only the rows of the domain, so it works on any design. The \code{\link{convey_prep}} function is needed only for the covariances between domains (see \code{\link{svyby.convey.design}}). If you use it, run it immediately after creating the design with \code{svydesign} or \code{svrepdesign} or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration.
#'
#' @author Djalma Pessoa, Guilherme Jacob, and Anthony Damico
#'
#' @seealso \code{\link{svyarpr}}
#'
#' @references Gloria Guzman and Melissa Kollar (2023). \emph{Income in the United States: 2022}. Current Population Reports P60-279.
#' Washington, DC: U.S. Census Bureau.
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
#' library(laeken)
#' data(eusilc) ; names( eusilc ) <- tolower( names( eusilc ) )
#' library(survey)
#' des_eusilc <- svydesign(ids = ~rb030, strata =~db040,  weights = ~rb050, data = eusilc)
#' des_eusilc <- convey_prep(des_eusilc)
#' svyisq(~eqincome, design=des_eusilc,.20 , quantile = TRUE)
#'
#' # replicate-weighted design
#' des_eusilc_rep <- as.svrepdesign( des_eusilc , type = "bootstrap" )
#' des_eusilc_rep <- convey_prep(des_eusilc_rep)
#'
#' svyisq( ~eqincome , design = des_eusilc_rep, .20 , quantile = TRUE )
#'
#' \dontrun{
#'
#' # linearized design using a variable with missings
#' svyisq( ~ py010n , design = des_eusilc, .20 )
#' svyisq( ~ py010n , design = des_eusilc , .20, na.rm = TRUE )
#' # replicate-weighted design using a variable with missings
#' svyisq( ~ py010n , design = des_eusilc_rep, .20 )
#' svyisq( ~ py010n , design = des_eusilc_rep , .20,  na.rm = TRUE )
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
#' svyisq( ~ eqincome , design = dbd_eusilc, .20 )
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @export
svyisq <-
  function(formula, design, ...) {
    check_variables(formula)
    UseMethod("svyisq", design)
  }

#' @rdname svyisq
#' @export
svyisq.survey.design <-
  function(formula ,
           design ,
           alpha ,
           quantile = FALSE ,
           upper = FALSE ,
           na.rm = FALSE ,
           deff = FALSE ,
           linearized = FALSE ,
           influence = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           bandwidth = "N" ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_bandwidth(bandwidth)
    check_order(alpha , "alpha")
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
    q_alpha <- name_values(rep(NA_real_ , length(labels)) , labels)
    for (v in seq_along(labels)) {
      isq <- isq_linearized(incvar[, v] , w[, v] , alpha , upper , bandwidth)
      estimate[v] <- isq$value
      q_alpha[v] <- isq$quantile
      lin[, v] <- isq$lin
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
    attr(rval , "statistic") <- "isq"
    if (quantile) attr(rval , "quantile") <- q_alpha
    class(rval) <- c("cvystat" , "svystat")
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * w
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , w , estimate , return.if , design , total = TRUE)
    if (linearized || influence || return.if != "none")
      attr(rval , "index") <-
        if (is.null(design$full_weights)) row_numbers(design$variables)
        else as.numeric(seq_len(nrow(lin)))
    if (is.character(deff) || deff) attr(rval , "deff") <- deff.estimate

    rval
  }

#' @rdname svyisq
#' @export
svyisq.svyrep.design <-
  function(formula ,
           design ,
           alpha ,
           quantile = FALSE ,
           upper = FALSE ,
           na.rm = FALSE ,
           deff = FALSE ,
           linearized = FALSE ,
           return.replicates = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           bandwidth = "N" ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_bandwidth(bandwidth)
    check_order(alpha , "alpha")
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
    q_alpha <- name_values(rep(NA_real_ , length(labels)) , labels)
    for (v in seq_along(labels)) {
      rows <- which(used[, v])
      y <- incvar[rows , v]

      qfun <- quantile_function(y)
      q_alpha[v] <- qfun(w[rows , v] , alpha)
      ComputeIsq <- function(w) {
        below <- weighted_total(y * (y <= qfun(w , alpha)) , w)
        if (upper) weighted_total(y , w) - below else below
      }
      # the total is missing if nobody is in the domain, as in linearized designs. it is zero in
      # the replicates with nobody from the domain, as in svytotal()
      estimate[v] <- if (any(w[rows , v] != 0)) ComputeIsq(w[rows , v]) else NA_real_
      qq[[v]] <- replicate_estimates(design , w[, v] , rows , ComputeIsq)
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
        lin[, v] <- isq_linearized(incvar[, v] , w[, v] , alpha , upper , bandwidth)$lin
      lin[w == 0] <- 0
    }

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , w , replace = identical(deff , "replace"))

    # build result object
    rval <- estimate
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "isq"
    if (quantile) attr(rval , "quantile") <- q_alpha
    class(rval) <- c("cvystat" , "svrepstat")
    if (linearized) attr(rval , "linearized") <- lin
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , w , estimate , return.if , design , total = TRUE)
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

#' @rdname svyisq
#' @export
svyisq.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svyisq", design)
  }

# total income below (or above) a quantile, and its linearized variable
isq_linearized <- function(y , w , alpha , upper = FALSE , bandwidth = "N") {
  q_alpha <- computeQuantiles(y , w , alpha)
  value <- sum(y * (y <= q_alpha) * w)
  iq <- quantile_linearized(y , w , alpha , q_alpha , bandwidth)
  lin <-
    y * (y <= q_alpha) + kernel_density(y , w , q_alpha , bandwidth , FUN = "big_s") * iq
  if (upper) {
    value <- sum(w * y) - value
    lin <- y - lin
  }
  list(value = value , lin = ifelse(w != 0 , lin , 0) , quantile = q_alpha)
}
