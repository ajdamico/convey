#' Gini coefficient
#'
#' Estimate the Gini coefficient, an inequality measure
#'
#' @param formula a formula specifying the income variable
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param na.rm Should cases with missing values be dropped?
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
#' @author Djalma Pessoa, Guilherme Jacob, and Anthony Damico
#'
#' @seealso \code{\link{svyarpr}}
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
    check_one_variable(formula)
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
           ...) {
    # check the design
    check_design(design , prepared = FALSE)

    # collect income data
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]

    # collect weights of the domain
    w <- as.vector(weights(design , "sampling"))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) w[is.na(incvar)] <- 0
    incvar[w == 0] <- 0

    # point estimate
    estimate <- CalcGini(incvar , w)

    # name of the estimate
    labels <- income_name(formula)

    # linearized variable
    lin <- matrix(0 , length(w) , 1)
    lin[w > 0 , ] <- CalcGini_IF(incvar , w)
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
    attr(rval , "statistic") <- "gini"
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

#' @rdname svygini
#' @export
svygini.svyrep.design <-
  function(formula ,
           design ,
           na.rm = FALSE ,
           deff = FALSE ,
           linearized = FALSE ,
           return.replicates = FALSE ,
           ...) {
    # check the design
    check_design(design , prepared = FALSE)

    # collect income data
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]

    # collect weights of the domain
    w <- as.vector(weights(design , "sampling"))

    # treat missing values: rows with a weight of zero do not count
    missings <- na.rm & is.na(incvar)
    w[missings] <- 0

    # rows used by the replicates. without convey_prep, a row can have replicate
    # weights and a sampling weight of zero
    rows <- if (is.null(design$full_weights)) which(!missings) else which(w != 0)
    rows <- rows[order(incvar[rows])]
    y <- incvar[rows]
    incvar[w == 0] <- 0

    # compute point estimate and replicates
    estimate <- CalcGini(y , w[rows])
    qq <- replicate_estimates(design , w , rows , function(wi) CalcGini(y , wi))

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
      lin <- matrix(0 , length(w) , 1)
      lin[w > 0 , ] <- CalcGini_IF(incvar , w)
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
    attr(rval , "statistic") <- "gini"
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

#' @rdname svygini
#' @export
svygini.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svygini", design)
  }


# gini estimate function
CalcGini <-
  function(x, pw) {
    # filter observations
    x <- x[pw > 0]
    pw <- pw[pw > 0]

    # reorder, unless the incomes are already sorted
    if (!isFALSE(is.unsorted(x))) {
      ordx <- order(x)
      pw <- pw[ordx]
      x <- x[ordx]
    }

    # intermediate estimates
    N <- sum(pw)
    n <- length(x)
    big_t <- sum(x * pw)
    r <- cumsum(pw)
    Num <- sum((2 * r - 1) * x * pw)
    Den <- N * big_t

    # gini estimate
    (Num / Den) - 1

  }

# gini linearized function
CalcGini_IF <- function(x , pw) {
  # filter observations
  x <- x[pw > 0]
  pw <- pw[pw > 0]

  # collect indices
  ind <- names(pw)

  # reorder observations
  ordx <- order(x)
  pw <- pw[ordx]
  x <- x[ordx]

  # population size
  N <- sum(pw)

  # total income
  Y <- sum(x * pw)

  # cumulative weight
  r <- cumsum(pw)

  # partial weighted function
  G <- cumsum(x * pw)
  T1 <-
    list(value = sum(r * x * pw) , lin = (Y - G + x * pw + r * x))
  T2 <- list(value = sum(x * pw), lin = x)
  T3 <- list(value = sum(pw) , lin = rep(1 , length(x)))

  # get T1
  list_all <- list(T1 = T1, T2 = T2, T3 = T3)
  GINI <-
    contrastinf(quote((2 * T1 - T2) / (T2 * T3) - 1) , list_all)
  lingini <- as.numeric(GINI$lin)

  # flip back to original order
  lingini[ordx] <- lingini

  # add indices
  names(lingini) <- ind

  # return object
  return(lingini)

}
