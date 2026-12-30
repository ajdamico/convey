#' Gini coefficient
#'
#' Estimate the Gini coefficient, an inequality measure
#'
#' @param formula a formula specifying the income variable, or several, such as \code{~ y1 + y2} (see the section \emph{Several variables})
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param na.rm Should cases with missing values be dropped?
#' @param deff Return the design effect (see \code{survey::svymean})
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation is outside the domain.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.if Which form of the linearized variable should be returned? \code{"none"}, \code{"linearized"}, \code{"influence"}, \code{"hampel"} (the influence function) or \code{"rif"} (the recentered influence function). See the section \emph{Linearized variables and influence functions}.
#' @param estimator which estimator should be used? \code{"osier"} (the default) is the one of Osier (2009), and \code{"eurostat"} the one of Eurostat, which does not depend on the scale of the weights. See the section \emph{Formulas}.
#' @param return.replicates Return the replicate estimates?
#' @param ... future expansion
#'
#' @details this measure uses only the rows of the domain, so it works on any design. The \code{\link{convey_prep}} function is needed only for the covariances between domains (see \code{\link{svyby.convey.design}}). If you use it, run it immediately after creating the design with \code{svydesign} or \code{svrepdesign} or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration.
#'
#' @section Formulas:
#' Let \eqn{y_k} be the income of person \eqn{k}, \eqn{w_k} the sampling weight, which is zero outside the domain, \eqn{\hat{N} = \sum_k w_k} the estimated population size, \eqn{\hat{Y} = \sum_k w_k y_k} the estimated total income, \eqn{r_k = \sum_{j : y_j \leq y_k} w_j} the weight of the people with incomes up to \eqn{y_k}, and \eqn{G_k = \sum_{j : y_j \leq y_k} w_j y_j} their total income. With the people sorted by income and \eqn{R_k} the sum of the weights up to person \eqn{k}, the estimator with \code{estimator = "osier"}, the one in the program of Osier (2009), is
#' \deqn{\hat{G} = \frac{2 \hat{T} - \hat{Y}}{\hat{N} \hat{Y}} - 1 , \quad \hat{T} = \sum_k w_k R_k y_k}
#' and its linearized variable, in the domain, is
#' \deqn{z_k = \frac{2 ( \hat{Y} - G_k + r_k y_k + w_k y_k )}{\hat{N} \hat{Y}} - \frac{2 \hat{T} y_k}{\hat{N} \hat{Y}^2} - \frac{\hat{G} + 1}{\hat{N}}}
#'
#' With \code{estimator = "eurostat"}, the estimator is
#' \deqn{\hat{G} = \frac{2 \hat{T} - \sum_k w_k^2 y_k}{\hat{N} \hat{Y}} - 1}
#' and its linearized variable, in the domain, is
#' \deqn{z_k = \frac{2 ( \hat{Y} - G_k + r_k y_k )}{\hat{N} \hat{Y}} - \frac{( \hat{G} + 1 ) y_k}{\hat{Y}} - \frac{\hat{G} + 1}{\hat{N}}}
#' This is the estimator of equation 6 of Langel and Tille (2013), with the linearized variable of their equation 12, and the one of equation 10 of Alfons and Templ (2013), who follow Eurostat.
#'
#' The two estimators are equal if all the weights are one. Otherwise, \code{"osier"} minus \code{"eurostat"} is \eqn{\sum_k w_k ( w_k - 1 ) y_k / ( \hat{N} \hat{Y} )}. With weights that add up to the size of the population, this is about one over the number of people in the sample, so it matters only in small domains. With weights much smaller than one, \code{"osier"} is too low. The result of \code{"eurostat"} does not depend on the scale of the weights.
#'
#' With both estimators, neither the estimate nor the linearized variable depends on the order of the rows, also if some people have the same income. With \code{"eurostat"}, people with the same income have the same linearized variable. With \code{"osier"}, the linearized variables of two people with the same income differ only by the term with their own weights, \eqn{2 w_k y_k / ( \hat{N} \hat{Y} )}, which is very small in large samples.
#'
#' Negative incomes are accepted. The index can then be larger than one or, if the total income is negative, smaller than zero.
#'
#' @inheritSection linearized_variables Linearized variables and influence functions
#' @inheritSection linearized_variables Several variables
#'
#' @return Object of class \code{cvystat}, and also \code{svystat} or, in replicate-weighted designs, \code{svrepstat}: the estimates, with the attributes \code{var}, their variance or, if there are several, their covariance matrix, and \code{statistic}, the name of the measure. The functions \code{coef}, \code{SE}, \code{vcov} and \code{confint} work on it. With \code{return.replicates = TRUE}, the result of a replicate-weighted design is a list with this object, \code{mean}, and the estimates of the replicates, \code{replicates}.
#'
#' @author Djalma Pessoa, Guilherme Jacob, and Anthony Damico
#'
#' @seealso \code{\link{svyarpr}}
#'
#' @references Guillaume Osier (2009). Variance estimation for complex indicators
#' of poverty and inequality using linearization techniques. \emph{Survey Research Methods}, Vol.3, No.3, pp. 167-195,
#' ISSN 1864-3361, URL \url{https://ojs.ub.uni-konstanz.de/srm/article/view/369}.
#'
#' Jean-Claude Deville (1999). Variance estimation for complex statistics and estimators:
#' linearization and residual techniques. Survey Methodology, 25, 193-203,
#' URL \url{https://www150.statcan.gc.ca/n1/en/catalogue/12-001-X19990024882}.
#'
#' Andreas Alfons and Matthias Templ (2013). Estimation of social exclusion indicators from
#' complex surveys: the R package laeken. \emph{Journal of Statistical Software}, Vol.54, No.15,
#' pp. 1-25, DOI \doi{10.18637/jss.v054.i15}.
#'
#' Matti Langel and Yves Tille (2013). Variance estimation of the Gini index: revisiting a
#' result several times published. \emph{Journal of the Royal Statistical Society: Series A},
#' Vol.176, No.2, pp. 521-540, DOI \doi{10.1111/j.1467-985X.2012.01048.x}.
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
#' des_eusilc <- convey_prep(des_eusilc)
#'
#' svygini( ~eqincome , design = des_eusilc )
#'
#' # estimator that does not depend on the scale of the weights
#' svygini( ~eqincome , design = des_eusilc , estimator = "eurostat" )
#'
#' # replicate-weighted design
#' des_eusilc_rep <- as.svrepdesign( des_eusilc , type = "bootstrap" )
#' des_eusilc_rep <- convey_prep(des_eusilc_rep)
#'
#' svygini( ~eqincome , design = des_eusilc_rep )
#'
#' \dontrun{
#'
#' # linearized design using a variable with missings
#' svygini( ~ py010n , design = des_eusilc )
#' svygini( ~ py010n , design = des_eusilc , na.rm = TRUE )
#' # replicate-weighted design using a variable with missings
#' svygini( ~ py010n , design = des_eusilc_rep )
#' svygini( ~ py010n , design = des_eusilc_rep , na.rm = TRUE )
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
#' svygini( ~ eqincome , design = dbd_eusilc )
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @export
svygini <-
  function(formula, design, ...) {
    check_variables(formula)
    UseMethod("svygini", design)
  }

#' @rdname svygini
#' @export
svygini.survey.design <-
  function(formula ,
           design ,
           na.rm = FALSE ,
           deff = FALSE ,
           linearized = FALSE ,
           influence = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           estimator = c("osier" , "eurostat") ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    estimator <- match.arg(estimator)
    check_design(design)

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
    for (v in seq_along(labels)) {
      estimate[v] <- CalcGini(incvar[, v] , w[, v] , estimator)
      lin[, v] <- CalcGini_IF(incvar[, v] , w[, v] , estimator)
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
    attr(rval , "statistic") <- "gini"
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

#' @rdname svygini
#' @export
svygini.svyrep.design <-
  function(formula ,
           design ,
           na.rm = FALSE ,
           deff = FALSE ,
           linearized = FALSE ,
           return.replicates = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           estimator = c("osier" , "eurostat") ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    estimator <- match.arg(estimator)
    check_design(design)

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
    for (v in seq_along(labels)) {
      rows <- which(used[, v])
      rows <- rows[order(incvar[rows , v])]
      y <- incvar[rows , v]

      estimate[v] <- CalcGini(y , w[rows , v] , estimator)
      qq[[v]] <- replicate_estimates(design , w[, v] , rows , function(wi) CalcGini(y , wi , estimator))
    }
    qq <- do.call(cbind , qq)
    incvar[w == 0] <- 0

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
        lin[, v] <- CalcGini_IF(incvar[, v] , w[, v] , estimator)
      lin[w == 0] <- 0
    }

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , w , replace = identical(deff , "replace"))

    # build result object
    rval <- estimate
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "gini"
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

#' @rdname svygini
#' @export
svygini.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svygini", design)
  }


# gini estimate function
CalcGini <-
  function(y, w, estimator = c("osier" , "eurostat")) {
    # stop if the estimator is unknown
    estimator <- match.arg(estimator)

    # filter observations
    y <- y[w != 0]
    w <- w[w != 0]

    # reorder, unless the incomes are already sorted
    if (!isFALSE(is.unsorted(y))) {
      ordx <- order(y)
      w <- w[ordx]
      y <- y[ordx]
    }

    # intermediate estimates
    N <- sum(w)
    n <- length(y)
    big_t <- sum(y * w)
    r <- cumsum(w)
    own <- if (estimator == "osier") 1 else w
    Num <- sum((2 * r - own) * y * w)
    Den <- N * big_t

    # gini estimate
    (Num / Den) - 1

  }

# gini linearized function
CalcGini_IF <- function(y , w , estimator = c("osier" , "eurostat")) {
  # stop if the estimator is unknown
  estimator <- match.arg(estimator)

  # filter observations
  w.all <- w
  y <- y[w != 0]
  w <- w[w != 0]

  # reorder observations
  ordx <- order(y)
  w <- w[ordx]
  y <- y[ordx]

  # population size
  N <- sum(w)

  # total income
  Y <- sum(y * w)

  # cumulative weight
  r <- cumsum(w)

  # partial weighted function
  G <- cumsum(y * w)
  T1 <-
    list(value = sum(r * y * w) , lin = (Y - G + y * w + r * y))
  T2 <- list(value = sum(y * w), lin = y)
  T3 <- list(value = sum(w) , lin = rep(1 , length(y)))

  # term subtracted from twice T1
  T4 <- if (estimator == "osier") T2 else list(value = sum(w ^ 2 * y) , lin = 2 * w * y)

  # get the linearized variable
  list_all <- list(T1 = T1, T2 = T2, T3 = T3, T4 = T4)
  GINI <-
    contrastinf(quote((2 * T1 - T4) / (T2 * T3) - 1) , list_all)
  lingini <- as.numeric(GINI$lin)

  # flip back to original order
  lingini[ordx] <- lingini

  # return object, with zeros in the rows with zero weight
  lin <- rep(0 , length(w.all))
  lin[w.all != 0] <- lingini
  lin

}
