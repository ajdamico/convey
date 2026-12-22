#' J-divergence measure
#'
#' Estimate the J-divergence measure, an entropy-based measure of inequality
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
#' This measure only allows for strictly positive variables.
#'
#' @return Object of class "\code{cvystat}", which are vectors with a "\code{var}" attribute giving the variance and a "\code{statistic}" attribute giving the name of the statistic.
#'
#' @author Guilherme Jacob, Djalma Pessoa, and Anthony Damico
#'
#' @seealso \code{\link{svygei}}
#'
#' @references Nicholas Rohde (2016). J-divergence measurements of economic inequality.
#' J. R. Statist. Soc. A, v. 179, Part 3 (2016), pp. 847-870.
#' DOI \doi{10.1111/rssa.12153}.
#'
#' Martin Biewen and Stephen Jenkins (2002). Estimation of Generalized Entropy
#' and Atkinson Inequality Indices from Complex Survey Data. \emph{DIW Discussion Papers},
#' No.345,
#' URL \url{https://www.diw.de/documents/publikationen/73/diw_01.c.40394.de/dp345.pdf}.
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
#' svyjdiv( ~eqincome , design = subset( des_eusilc , eqincome > 0 ) )
#'
#' # replicate-weighted design
#' des_eusilc_rep <- as.svrepdesign( des_eusilc , type = "bootstrap" )
#' des_eusilc_rep <- convey_prep(des_eusilc_rep)
#'
#' svyjdiv( ~eqincome , design = subset( des_eusilc_rep , eqincome > 0 ) )
#'
#' \dontrun{
#'
#' # linearized design using a variable with missings
#' svyjdiv( ~py010n , design = subset( des_eusilc , py010n > 0 | is.na( py010n ) ) )
#' svyjdiv( ~py010n , design = subset( des_eusilc , py010n > 0 | is.na( py010n ) ), na.rm = TRUE )
#' # replicate-weighted design using a variable with missings
#' svyjdiv( ~py010n , design = subset( des_eusilc_rep , py010n > 0 | is.na( py010n ) ) )
#' svyjdiv( ~py010n , design = subset( des_eusilc_rep , py010n > 0 | is.na( py010n ) ) , na.rm = TRUE )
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
#' svyjdiv( ~eqincome , design = subset( dbd_eusilc , eqincome > 0 ) )
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @export
svyjdiv <-
  function(formula, design, ...) {
    check_one_variable(formula)
    UseMethod("svyjdiv", design)
  }

#' @rdname svyjdiv
#' @export
svyjdiv.survey.design <-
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

    # treat non-positive incomes
    if (any(incvar[w != 0] <= 0 , na.rm = TRUE))
      stop(
        "The J-divergence measure is defined for strictly positive variables only.  Negative and zero values not allowed."
      )

    # point estimate
    estimate <- CalcJDiv(incvar , w)

    # name of the estimate
    labels <- income_name(formula)

    # linearized variable
    lin <- as.matrix(CalcJDiv_IF(incvar , w))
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
    attr(rval , "statistic") <- "j-divergence"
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

#' @rdname svyjdiv
#' @export
svyjdiv.svyrep.design <-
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
    y <- incvar[rows]
    incvar[w == 0] <- 0

    # treat non-positive incomes
    if (any(incvar[w != 0] <= 0 , na.rm = TRUE))
      stop(
        "The J-divergence measure is defined for strictly positive variables only.  Negative and zero values not allowed."
      )

    # compute point estimate and replicates
    estimate <- CalcJDiv(y , w[rows])
    score <- CalcJDiv_Score(y)
    qq <- replicate_estimates(design , w , rows , function(wi) CalcJDiv(y , wi , score))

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
      lin <- as.matrix(CalcJDiv_IF(incvar , w))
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
    attr(rval , "statistic") <- "j-divergence"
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

#' @rdname svyjdiv
#' @export
svyjdiv.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svyjdiv", design)
  }


# point estimate function
CalcJDiv <-  function(y , w , score = CalcJDiv_Score(y)) {

  # filter observations
  w[which(y <= 0)] <- 0

  # compute point estimate, with the logarithms of the incomes as the score
  N <- sum( w )
  mu <- weighted_total(y , w) / N
  weighted_total(( y - mu ) * score , w) / ( N * mu )

}

# part of the index that depends only on the incomes
CalcJDiv_Score <- function(y) CalcGEI_Score(y , 0)

# function to compute linearized function
CalcJDiv_IF <-  function(y , w) {

  # filter observations
  w <- ifelse( y > 0 & w != 0 , w , 0 )
  y <- ifelse( w!=0 , y , 1 )

  # compute intermediate statistics
  Ntot <- sum( w )
  Ytot <- sum( y * w )
  Ybar <- Ytot / Ntot
  jdiv <-
    sum(ifelse(w > 0 ,  w * ((y / Ybar) - 1) * log(y / Ybar) , 0)) / Ntot
  gei1 <-
    sum(w * ifelse(w > 0 , (y / Ybar) * log(y / Ybar) , 0)) / Ntot

  # linearized function under fixed mean
  u.score <- (((y / Ybar) - 1) * log(y / Ybar))
  lin.fixed <- (u.score - jdiv) / Ntot

  # derivative wrt mean
  # djdiv.dYbar <- 1/Ybar - sum( w * (y/Ybar) * ( log( y/Ybar ) + 1 ) ) / Ytot
  djdiv.dYbar <- -gei1 / Ybar
  I.Ybar <- (y - Ybar) / Ntot

  # compute final linearized function
  lin <- lin.fixed + djdiv.dYbar * I.Ybar

  # fix domains
  lin <- ifelse(w > 0 , lin , 0)

  # return final linearized function
  return(lin)

}
