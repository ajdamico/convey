#' Gender pay gap
#'
#' Estimate the difference between the average gross hourly earnings of men and women, as a proportion of the average of men: 0.10 is a gap of 10\%. It is the definition of Eurostat, as in section 3.3 of Alfons and Templ (2013).
#'
#'
#' @param formula a formula specifying the gross hourly earnings variable, or several, such as \code{~ y1 + y2} (see the section \emph{Several variables})
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param sex formula with a factor or character variable with the labels 'male' and 'female', in any order
#' @param na.rm Should cases with missing values be dropped?
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation is outside the domain.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.if Which form of the linearized variable should be returned? \code{"none"}, \code{"linearized"}, \code{"influence"}, \code{"hampel"} (the influence function) or \code{"rif"} (the recentered influence function). See the section \emph{Linearized variables and influence functions}.
#' @param return.replicates Return the replicate estimates?
#' @param ... future expansion
#'
#' @details this measure uses only the rows of the domain, so it works on any design. The \code{\link{convey_prep}} function is needed only for the covariances between domains (see \code{\link{svyby.convey.design}}). If you use it, run it immediately after creating the design with \code{svydesign} or \code{svrepdesign} or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration.
#'
#' In replicate-weighted designs, the replicates without men or without women in the domain are left out of the variance, with a warning. Each variable leaves out only its own.
#'
#' The gap has no clear meaning if the mean income of men is zero or negative, as it can be with negative incomes, and there is no warning.
#'
#' @section Formulas:
#' Let \eqn{y_k} be the income of person \eqn{k}, \eqn{w_k} the sampling weight, which is zero outside the domain, and, for each sex \eqn{s} (\eqn{F} for women and \eqn{M} for men), \eqn{S_{k s}} an indicator that is 1 if person \eqn{k} is of that sex and 0 otherwise, \eqn{\hat{N}_s = \sum_k w_k S_{k s}}, and \eqn{\hat{\mu}_s = \sum_k w_k S_{k s} y_k / \hat{N}_s}. The estimator is
#' \deqn{\hat{\Delta} = 1 - \frac{\hat{\mu}_F}{\hat{\mu}_M}}
#' and its linearized variable, in the domain, is
#' \deqn{z_k = - \frac{1}{\hat{\mu}_M} \cdot \frac{S_{k F} ( y_k - \hat{\mu}_F )}{\hat{N}_F} + \frac{\hat{\mu}_F}{\hat{\mu}_M^2} \cdot \frac{S_{k M} ( y_k - \hat{\mu}_M )}{\hat{N}_M}}
#'
#' @inheritSection linearized_variables Linearized variables and influence functions
#' @inheritSection linearized_variables Several variables
#'
#' @return Object of class \code{cvystat}, and also \code{svystat} or, in replicate-weighted designs, \code{svrepstat}: the estimates, with the attributes \code{var}, their variance or, if there are several, their covariance matrix, and \code{statistic}, the name of the measure. The functions \code{coef}, \code{SE}, \code{vcov} and \code{confint} work on it. With \code{return.replicates = TRUE}, the result of a replicate-weighted design is a list with this object, \code{mean}, and the estimates of the replicates, \code{replicates}.
#'
#' @author Djalma Pessoa and Anthony Damico
#'
#' @seealso \code{\link{svyarpt}}
#'
#' @references Andreas Alfons and Matthias Templ (2013). Estimation of social exclusion indicators from
#' complex surveys: The R package laeken. \emph{Journal of Statistical Software}, Vol.54, No.15,
#' pp. 1-25, DOI \doi{10.18637/jss.v054.i15}.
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
#' library(survey)
#' data(ses)
#' names( ses ) <- gsub( "size" , "size_" , tolower( names( ses ) ) )
#' des_ses <- svydesign(id=~1, weights=~weights, data=ses)
#' des_ses <- convey_prep(des_ses)
#'
#' # linearized design
#' svygpg(~earningshour, des_ses, ~sex)
#' # replicate-weighted design
#' des_ses_rep <-  as.svrepdesign( des_ses , type = "bootstrap" )
#' des_ses_rep <- convey_prep(des_ses_rep)
#'
#' svygpg(~earningshour, des_ses_rep, ~sex)
#'
#' \dontrun{
#'
#' # database-backed design
#' library(RSQLite)
#' library(DBI)
#' dbfile <- tempfile()
#' conn <- dbConnect( RSQLite::SQLite() , dbfile )
#' dbWriteTable( conn , 'ses' , ses )
#'
#' dbd_ses <- svydesign(id=~1, weights=~weights, data="ses", dbname=dbfile, dbtype="SQLite")
#' dbd_ses <- convey_prep( dbd_ses )
#'
#' svygpg(formula=~earningshour, design=dbd_ses, sex= ~sex)
#'
#' dbRemoveTable( conn , 'ses' )
#'
#' }
#'
#' @export
svygpg <-
  function(formula, design, ...) {
    check_variables(formula)
    UseMethod("svygpg", design)
  }

#' @rdname svygpg
#' @export
svygpg.survey.design <-
  function(formula ,
           design ,
           sex ,
           na.rm = FALSE ,
           linearized = FALSE ,
           influence = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_one_variable(sex , "sex")
    check_design(design)

    # collect wage data and sex, with one column for each variable
    incvar <- income_data(formula , design)
    sexvar <- model.frame(sex , design$variables , na.action = na.pass)[[1]]

    # name of each estimate
    labels <- income_names(formula)

    # collect weights of the domain, with one column for each variable
    w <- matrix(weights(design , "sampling") , nrow(incvar) , length(labels))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) w[is.na(incvar) | is.na(sexvar)] <- 0
    incvar[w == 0] <- 0

    # point estimates and linearized variables
    estimate <- rep(NA_real_ , length(labels))
    lin <- matrix(0 , nrow(incvar) , length(labels) , dimnames = list(rownames(design$variables) , labels))
    for (v in seq_along(labels)) {
      # one indicator for women and one for men
      xx <- sex_indicators(sexvar , w[, v])

      gpg <- gpg_linearized(incvar[, v] , w[, v] , xx)
      estimate[v] <- gpg$value
      lin[, v] <- gpg$lin
    }
    lin[w == 0] <- 0

    # compute variance. it is missing if the estimate cannot be computed
    valid <- colSums(!is.finite(lin * w)) == 0 & !is.na(estimate)
    variance <- matrix(NA_real_ , length(labels) , length(labels) , dimnames = list(labels , labels))
    if (any(valid))
      variance[valid , valid] <-
        linearized_variance((lin * w)[, valid , drop = FALSE] , design)
    variance[is.nan(variance)] <- NA

    # build result object
    rval <- estimate
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "gpg"
    class(rval) <- c("cvystat" , "svystat")
    attr(rval , "lin") <- drop(lin)
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * w
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , w , estimate , return.if , design)
    if (linearized || influence || return.if != "none")
      attr(rval , "index") <-
        if (is.null(design$full_weights)) row_numbers(design$variables)
        else as.numeric(seq_len(nrow(lin)))

    rval
  }

#' @rdname svygpg
#' @export
svygpg.svyrep.design <-
  function(formula ,
           design ,
           sex ,
           na.rm = FALSE ,
           linearized = FALSE ,
           return.replicates = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_one_variable(sex , "sex")
    check_design(design)

    # collect wage data and sex, with one column for each variable
    incvar <- income_data(formula , design)
    sexvar <- model.frame(sex , design$variables , na.action = na.pass)[[1]]

    # name of each estimate
    labels <- income_names(formula)

    # collect weights of the domain, with one column for each variable
    w <- matrix(weights(design , "sampling") , nrow(incvar) , length(labels))

    # treat missing values: rows with a weight of zero do not count
    missings <- na.rm & (is.na(incvar) | is.na(sexvar))
    w[missings] <- 0

    # rows used by the estimate or by a replicate
    used <- replicate_rows(design , w , missings)

    # point estimates and replicates
    estimate <- rep(NA_real_ , length(labels))
    qq <- list()
    for (v in seq_along(labels)) {
      rows <- which(used[, v])
      y <- incvar[rows , v]

      # one indicator for women and one for men
      xx <- sex_indicators(sexvar , 1 * used[, v])[rows , , drop = FALSE]

      ComputeGpg <- function(w) {
        # rows with a weight of zero do not count, even if they have missing values
        in.use <- which(w != 0)
        weight <- xx[in.use , , drop = FALSE] * w[in.use]
        means <- colSums(weight * y[in.use]) / colSums(weight)
        1 - means[[1]] / means[[2]]
      }
      estimate[v] <- ComputeGpg(w[rows , v])
      qq[[v]] <- replicate_estimates(design , w[, v] , rows , ComputeGpg)
    }
    qq <- do.call(cbind , qq)
    incvar[w == 0] <- 0

    # compute variance. the replicates without men or without women are left out, with a
    # warning. it is missing if less than two can be computed
    variance <- matrix(NA_real_ , length(labels) , length(labels) , dimnames = list(labels , labels))
    replicate_variance <- function(v)
      survey::svrVar(
        qq[, v , drop = FALSE] ,
        design$scale ,
        design$rscales ,
        mse = design$mse ,
        coef = estimate[v]
      )
    if (!anyNA(qq) && nrow(qq) > 1) {
      variance[] <- replicate_variance(seq_along(labels))
    } else {
      # each variance uses the replicates of its own variable, and each covariance the ones
      # that both variables have
      for (v in seq_along(labels)) {
        if (sum(!is.na(qq[, v])) > 1) variance[v , v] <- replicate_variance(v)
        for (u in seq_len(v - 1))
          if (sum(stats::complete.cases(qq[, c(u , v)])) > 1)
            variance[u , v] <- variance[v , u] <- suppressWarnings(replicate_variance(c(u , v)))[1 , 2]
      }
    }

    # linearized variables
    if (linearized || return.if != "none") {
      lin <- matrix(0 , nrow(incvar) , length(labels) , dimnames = list(rownames(design$variables) , labels))
      for (v in seq_along(labels))
        lin[, v] <- gpg_linearized(incvar[, v] , w[, v] , sex_indicators(sexvar , w[, v]))$lin
      lin[w == 0] <- 0
    }

    # build result object
    rval <- estimate
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "gpg"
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

    rval
  }

#' @rdname svygpg
#' @export
svygpg.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svygpg", design)
  }

# one indicator for women and one for men, zero outside the domain
sex_indicators <- function(sex , w) {
  labels <- c("female" , "male")
  used <- unique(as.character(sex[w != 0 & !is.na(sex)]))
  if (!all(used %in% labels) || !all(labels %in% c(levels(sex) , as.character(sex))))
    stop("sex= must be a variable with the labels 'male' and 'female'.")
  xx <- sapply(labels , function(z) 1 * (as.character(sex) == z))
  xx <- matrix(xx , ncol = 2 , dimnames = list(NULL , labels))
  xx[w == 0 , ] <- 0
  xx
}

# gap between the means of men and women, and its linearized variable. xx has one
# indicator for women and one for men.
gpg_linearized <- function(y , w , xx) {
  # compute means
  popsize.est <- colSums(xx * w)
  means.est <- colSums(xx * w * y) / popsize.est

  # create linearization objects of the means of women and men
  linmat <- sweep(xx , 1 , y , "*") - sweep(xx , 2 , means.est , "*")
  linmat <- sweep(linmat , 2 , popsize.est , "/")
  R1 <- list(value = means.est[[1]] , lin = linmat[, 1])
  R2 <- list(value = means.est[[2]] , lin = linmat[, 2])
  contrastinf(quote(1 - R1 / R2) , list(R1 = R1 , R2 = R2))
}
