#' Generalized entropy index
#'
#' Estimate the generalized entropy index, a measure of inequality
#'
#' @param formula a formula specifying the income variable
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param epsilon a parameter that determines the sensitivity towards inequality in the top of the distribution. Defaults to epsilon = 1.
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
#' @author Guilherme Jacob, Djalma Pessoa and Anthony Damico
#'
#' @seealso \code{\link{svyatk}}
#'
#' @references Matti Langel (2012). Measuring inequality in finite population sampling.
#' PhD thesis: Universite de Neuchatel,
#' URL \url{https://doc.rero.ch/record/29204/files/00002252.pdf}.
#'
#' Martin Biewen and Stephen Jenkins (2002). Estimation of Generalized Entropy
#' and Atkinson Inequality Indices from Complex Survey Data. \emph{DIW Discussion Papers},
#' No.345,
#' URL \url{https://www.diw.de/documents/publikationen/73/diw_01.c.40394.de/dp345.pdf}.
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
#' # replicate-weighted design
#' des_eusilc_rep <- as.svrepdesign( des_eusilc , type = "bootstrap" )
#' des_eusilc_rep <- convey_prep(des_eusilc_rep)
#'
#' # linearized design
#' svygei( ~eqincome , subset(des_eusilc, eqincome > 0), epsilon = 0 )
#' svygei( ~eqincome , subset(des_eusilc, eqincome > 0), epsilon = .5 )
#' svygei( ~eqincome , subset(des_eusilc, eqincome > 0), epsilon = 1 )
#' svygei( ~eqincome , subset(des_eusilc, eqincome > 0), epsilon = 2 )
#'
#' # replicate-weighted design
#' svygei( ~eqincome , subset(des_eusilc_rep, eqincome > 0), epsilon = 0 )
#' svygei( ~eqincome , subset(des_eusilc_rep, eqincome > 0), epsilon = .5 )
#' svygei( ~eqincome , subset(des_eusilc_rep, eqincome > 0), epsilon = 1 )
#' svygei( ~eqincome , subset(des_eusilc_rep, eqincome > 0), epsilon = 2 )
#'
#' \dontrun{
#'
#' # linearized design using a variable with missings
#' svygei( ~py010n , subset(des_eusilc, py010n > 0 | is.na(py010n) ), epsilon = 0 )
#' svygei( ~py010n , subset(des_eusilc, py010n > 0 | is.na(py010n) ), epsilon = 0, na.rm = TRUE )
#' svygei( ~py010n , subset(des_eusilc, py010n > 0 | is.na(py010n) ), epsilon = .5 )
#' svygei( ~py010n , subset(des_eusilc, py010n > 0 | is.na(py010n) ), epsilon = .5, na.rm = TRUE )
#' svygei( ~py010n , subset(des_eusilc, py010n > 0 | is.na(py010n) ), epsilon = 1 )
#' svygei( ~py010n , subset(des_eusilc, py010n > 0 | is.na(py010n) ), epsilon = 1, na.rm = TRUE )
#' svygei( ~py010n , subset(des_eusilc, py010n > 0 | is.na(py010n) ), epsilon = 2 )
#' svygei( ~py010n , subset(des_eusilc, py010n > 0 | is.na(py010n) ), epsilon = 2, na.rm = TRUE )
#'
#' # replicate-weighted design using a variable with missings
#' svygei( ~py010n , subset(des_eusilc_rep, py010n > 0 | is.na(py010n) ), epsilon = 0 )
#' svygei( ~py010n , subset(des_eusilc_rep, py010n > 0 | is.na(py010n) ), epsilon = 0, na.rm = TRUE )
#' svygei( ~py010n , subset(des_eusilc_rep, py010n > 0 | is.na(py010n) ), epsilon = .5 )
#' svygei( ~py010n , subset(des_eusilc_rep, py010n > 0 | is.na(py010n) ), epsilon = .5, na.rm = TRUE )
#' svygei( ~py010n , subset(des_eusilc_rep, py010n > 0 | is.na(py010n) ), epsilon = 1 )
#' svygei( ~py010n , subset(des_eusilc_rep, py010n > 0 | is.na(py010n) ), epsilon = 1, na.rm = TRUE )
#' svygei( ~py010n , subset(des_eusilc_rep, py010n > 0 | is.na(py010n) ), epsilon = 2 )
#' svygei( ~py010n , subset(des_eusilc_rep, py010n > 0 | is.na(py010n) ), epsilon = 2, na.rm = TRUE )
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
#' # database-backed linearized design
#' svygei( ~eqincome , subset(dbd_eusilc, eqincome > 0), epsilon = 0 )
#' svygei( ~eqincome , dbd_eusilc, epsilon = .5 )
#' svygei( ~eqincome , subset(dbd_eusilc, eqincome > 0), epsilon = 1 )
#' svygei( ~eqincome , dbd_eusilc, epsilon = 2 )
#'
#' # database-backed linearized design using a variable with missings
#' svygei( ~py010n , subset(dbd_eusilc, py010n > 0 | is.na(py010n) ), epsilon = 0 )
#' svygei( ~py010n , subset(dbd_eusilc, py010n > 0 | is.na(py010n) ), epsilon = 0, na.rm = TRUE )
#' svygei( ~py010n , dbd_eusilc, epsilon = .5 )
#' svygei( ~py010n , dbd_eusilc, epsilon = .5, na.rm = TRUE )
#' svygei( ~py010n , subset(dbd_eusilc, py010n > 0 | is.na(py010n) ), epsilon = 1 )
#' svygei( ~py010n , subset(dbd_eusilc, py010n > 0 | is.na(py010n) ), epsilon = 1, na.rm = TRUE )
#' svygei( ~py010n , dbd_eusilc, epsilon = 2 )
#' svygei( ~py010n , dbd_eusilc, epsilon = 2, na.rm = TRUE )
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @export
svygei <-
  function(formula, design, ...) {
    check_one_variable(formula)
    UseMethod("svygei", design)
  }

#' @rdname svygei
#' @export
svygei.survey.design <-
  function(formula ,
           design ,
           epsilon = 1 ,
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
        "The GEI indices are defined for strictly positive variables only.\nNegative and zero values not allowed."
      )

    # point estimate
    estimate <- CalcGEI(incvar , w , epsilon)

    # name of the estimate
    labels <- income_name(formula)

    # linearized variable
    lin <- as.matrix(CalcGEI_IF(incvar , w , epsilon))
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
    attr(rval , "statistic") <- "gei"
    attr(rval , "epsilon") <- epsilon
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

#' @rdname svygei
#' @export
svygei.svyrep.design <-
  function(formula ,
           design ,
           epsilon = 1 ,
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
        "The GEI indices are defined for strictly positive variables only.\nNegative and zero values not allowed."
      )

    # compute point estimate and replicates
    estimate <- CalcGEI(y , w[rows] , epsilon)
    score <- CalcGEI_Score(y , epsilon)
    qq <-
      replicate_estimates(design , w , rows , function(wi) CalcGEI(y , wi , epsilon , score))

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
      lin <- as.matrix(CalcGEI_IF(incvar , w , epsilon))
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
    attr(rval , "statistic") <- "gei"
    attr(rval , "epsilon") <- epsilon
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

#' @rdname svygei
#' @export
svygei.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svygei", design)
  }


# function for point estimates
CalcGEI <-
  function(y , w , epsilon , score = CalcGEI_Score(y , epsilon)) {

    # filter observations
    w[which(y <= 0)] <- 0

    # intermediate stats
    N <- sum( w )
    Ybar <- weighted_total(y , w) / N
    mean.score <- weighted_total(score , w) / N

    # branch on epsilon
    if (epsilon == 0) {
      log(Ybar) - mean.score
    } else if (epsilon == 1) {
      mean.score / Ybar - log(Ybar)
    } else {
      (mean.score / Ybar ^ epsilon - 1) / (epsilon ^ 2 - epsilon)
    }

  }

# part of the index that depends only on the incomes. it is the same in all the
# replicates, which compute it once.
CalcGEI_Score <- function(y , epsilon) {
  y[which(y <= 0)] <- 1
  if (epsilon == 0) log(y) else if (epsilon == 1) y * log(y) else y ^ epsilon
}

# function for linearized functions
CalcGEI_IF <-
  function(y , w , epsilon) {

    # filter observations
    w <- ifelse( y > 0 & w != 0 , w , 0 )
    y <- ifelse( w!=0 , y , 1 )

    # compute intermediate
    N <- sum( w )
    Ytot <- sum( w * y )
    Ybar <- Ytot / N
    gei <- CalcGEI( y , w , epsilon )

    # income-inequality score
    uscore <- y / Ybar
    if (epsilon == 0)
      yscore <- -log(uscore)
    else if (epsilon == 1)
      yscore <- uscore * log(uscore)
    else
      yscore <- (uscore ^ epsilon - 1) / (epsilon ^ 2 - epsilon)

    # first term
    l1 <- (1 / N) * (yscore - gei)

    # second term
    if (epsilon == 0)
      partial.Ybar <- 1 / Ybar
    else if (epsilon == 1)
      partial.Ybar <- -(1 / Ybar) * (gei + 1)
    else
      partial.Ybar <-
      -(1 / (Ybar * (epsilon - 1))) * ((epsilon ^ 2 - epsilon) * gei + 1)
    lin.Ybar <- (y - Ybar) / N
    l2 <- partial.Ybar * lin.Ybar

    # linearized
    ll <- l1 + l2
    ll <- ifelse( w != 0 , ll , 0 )
    ll

  }
