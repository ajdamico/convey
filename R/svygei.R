#' Generalized entropy index
#'
#' Estimate the generalized entropy index, a measure of inequality
#'
#' @param formula a formula specifying the income variable, or several, such as \code{~ y1 + y2} (see the section \emph{Several variables})
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param epsilon a parameter that determines the sensitivity towards inequality in the top of the distribution: one number, which can be negative. Defaults to epsilon = 1.
#' @param na.rm Should cases with missing values be dropped?
#' @param deff Return the design effect (see \code{survey::svymean})
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation is outside the domain.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.if Which form of the linearized variable should be returned? \code{"none"}, \code{"linearized"}, \code{"influence"}, \code{"hampel"} (the influence function) or \code{"rif"} (the recentered influence function). See the section \emph{Linearized variables and influence functions}.
#' @param return.replicates Return the replicate estimates?
#' @param ... future expansion
#'
#' @details this measure uses only the rows of the domain, so it works on any design. The \code{\link{convey_prep}} function is needed only for the covariances between domains (see \code{\link{svyby.convey.design}}). If you use it, run it immediately after creating the design with \code{svydesign} or \code{svrepdesign} or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration.
#'
#' The incomes must be positive: the function stops if there are zero or negative ones in the domain. To leave them out, use \code{subset(design, income > 0)}, which changes the population of the estimate.
#'
#' @section Formulas:
#' Let \eqn{y_k} be the income of person \eqn{k}, \eqn{w_k} the sampling weight, which is zero outside the domain, \eqn{\hat{N} = \sum_k w_k} the estimated population size, \eqn{\hat{Y} = \sum_k w_k y_k} the estimated total income, \eqn{\hat{\mu} = \hat{Y} / \hat{N}} the mean income, \eqn{\varepsilon} the argument \code{epsilon}, and \eqn{u_k = y_k / \hat{\mu}}. The score of each income is \eqn{s_k = - \log ( u_k )} if \eqn{\varepsilon = 0}, \eqn{s_k = u_k \log ( u_k )} if \eqn{\varepsilon = 1}, and \eqn{s_k = ( u_k^{\varepsilon} - 1 ) / ( \varepsilon^2 - \varepsilon )} otherwise. The estimator is
#' \deqn{\hat{I} = \frac{1}{\hat{N}} \sum_k w_k s_k}
#' and its linearized variable, in the domain, is
#' \deqn{z_k = \frac{s_k - \hat{I}}{\hat{N}} + \hat{I}' \frac{y_k - \hat{\mu}}{\hat{N}}}
#' where \eqn{\hat{I}'} is the derivative of the index with respect to the mean: \eqn{1 / \hat{\mu}} if \eqn{\varepsilon = 0}, \eqn{- ( \hat{I} + 1 ) / \hat{\mu}} if \eqn{\varepsilon = 1}, and \eqn{- [ ( \varepsilon^2 - \varepsilon ) \hat{I} + 1 ] / [ ( \varepsilon - 1 ) \hat{\mu} ]} otherwise.
#'
#' @inheritSection linearized_variables Linearized variables and influence functions
#' @inheritSection linearized_variables Several variables
#'
#' @return Object of class \code{cvystat}, and also \code{svystat} or, in replicate-weighted designs, \code{svrepstat}: the estimates, with the attributes \code{var}, their variance or, if there are several, their covariance matrix, and \code{statistic}, the name of the measure. The functions \code{coef}, \code{SE}, \code{vcov} and \code{confint} work on it. With \code{return.replicates = TRUE}, the result of a replicate-weighted design is a list with this object, \code{mean}, and the estimates of the replicates, \code{replicates}.
#'
#' @author Guilherme Jacob, Djalma Pessoa and Anthony Damico
#'
#' @seealso \code{\link{svyatk}}
#'
#' @references Matti Langel (2012). Measuring inequality in finite population sampling.
#' PhD thesis: Universite de Neuchatel,
#' DOI \doi{10.35662/unine-thesis-2252}.
#'
#' Martin Biewen and Stephen Jenkins (2003). Estimation of Generalized Entropy
#' and Atkinson Inequality Indices from Complex Survey Data. \emph{DIW Discussion Papers},
#' No.345,
#' URL \url{https://www.diw.de/documents/publikationen/73/diw_01.c.40394.de/dp345.pdf}.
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
#' svygei( ~eqincome , subset(dbd_eusilc, eqincome > 0), epsilon = .5 )
#' svygei( ~eqincome , subset(dbd_eusilc, eqincome > 0), epsilon = 1 )
#' svygei( ~eqincome , subset(dbd_eusilc, eqincome > 0), epsilon = 2 )
#'
#' # database-backed linearized design using a variable with missings
#' svygei( ~py010n , subset(dbd_eusilc, py010n > 0 | is.na(py010n) ), epsilon = 0 )
#' svygei( ~py010n , subset(dbd_eusilc, py010n > 0 | is.na(py010n) ), epsilon = 0, na.rm = TRUE )
#' svygei( ~py010n , subset(dbd_eusilc, py010n > 0 | is.na(py010n) ), epsilon = .5 )
#' svygei( ~py010n , subset(dbd_eusilc, py010n > 0 | is.na(py010n) ), epsilon = .5, na.rm = TRUE )
#' svygei( ~py010n , subset(dbd_eusilc, py010n > 0 | is.na(py010n) ), epsilon = 1 )
#' svygei( ~py010n , subset(dbd_eusilc, py010n > 0 | is.na(py010n) ), epsilon = 1, na.rm = TRUE )
#' svygei( ~py010n , subset(dbd_eusilc, py010n > 0 | is.na(py010n) ), epsilon = 2 )
#' svygei( ~py010n , subset(dbd_eusilc, py010n > 0 | is.na(py010n) ), epsilon = 2, na.rm = TRUE )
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
    check_variables(formula)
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
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_design(design)
    check_epsilon(epsilon)

    # collect income data, with one column for each variable
    incvar <- income_data(formula , design)

    # name of each estimate
    labels <- income_names(formula)

    # collect weights of the domain, with one column for each variable
    w <- matrix(weights(design , "sampling") , nrow(incvar) , length(labels))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) w[is.na(incvar)] <- 0
    incvar[w == 0] <- 0

    # treat non-positive incomes
    if (any(incvar[w != 0] <= 0 , na.rm = TRUE))
      stop(
        "The GEI indices are defined for strictly positive variables only.\nNegative and zero values not allowed."
      )

    # point estimates and linearized variables
    estimate <- rep(NA_real_ , length(labels))
    lin <- matrix(0 , nrow(incvar) , length(labels) , dimnames = list(rownames(design$variables) , labels))
    for (v in seq_along(labels)) {
      estimate[v] <- CalcGEI(incvar[, v] , w[, v] , epsilon)
      lin[, v] <- CalcGEI_IF(incvar[, v] , w[, v] , epsilon)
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
    attr(rval , "statistic") <- "gei"
    attr(rval , "epsilon") <- epsilon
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
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_design(design)
    check_epsilon(epsilon)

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

    # treat non-positive incomes
    if (any(incvar[used] <= 0 , na.rm = TRUE))
      stop(
        "The GEI indices are defined for strictly positive variables only.\nNegative and zero values not allowed."
      )

    # point estimates and replicates
    estimate <- rep(NA_real_ , length(labels))
    qq <- list()
    for (v in seq_along(labels)) {
      rows <- which(used[, v])
      y <- incvar[rows , v]

      estimate[v] <- CalcGEI(y , w[rows , v] , epsilon)
      score <- CalcGEI_Score(y , epsilon)
      qq[[v]] <-
        replicate_estimates(design , w[, v] , rows , function(wi) CalcGEI(y , wi , epsilon , score))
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
        lin[, v] <- CalcGEI_IF(incvar[, v] , w[, v] , epsilon)
      lin[w == 0] <- 0
    }

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , w , replace = identical(deff , "replace"))

    # build result object
    rval <- estimate
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "gei"
    attr(rval , "epsilon") <- epsilon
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

#' @rdname svygei
#' @export
svygei.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svygei", design)
  }


check_epsilon <- function(epsilon) {
  if (!is.numeric(epsilon) || length(epsilon) != 1 || !is.finite(epsilon))
    stop("epsilon= must be one number." , call. = FALSE)
}

# with epsilon close to 0 or to 1, the formula of the help page divides two numbers that are
# almost zero. so the powers are computed with expm1(), and the terms whose weighted sum is
# zero are left out of the scores. each value of epsilon uses the formula of the closest limit.
near_zero <- function(epsilon) abs(epsilon) < abs(epsilon - 1)

# function for point estimates. the incomes are divided by a constant, so that the powers
# do not overflow.
CalcGEI <-
  function(y , w , epsilon , score = CalcGEI_Score(ifelse(w == 0 , 0 , y) , epsilon)) {

    # filter observations
    w[which(y <= 0)] <- 0

    # intermediate stats
    N <- sum( w )
    Ybar <- weighted_total(y , w) / N
    log.mean <- log(Ybar) - score$center
    mean.score <- weighted_total(score$value , w) / N
    if (!near_zero(epsilon)) mean.score <- mean.score / Ybar

    # branch on epsilon
    if (epsilon == 0) {
      log.mean - mean.score
    } else if (epsilon == 1) {
      mean.score - log.mean
    } else {
      power <- if (near_zero(epsilon)) epsilon else epsilon - 1
      expm1(log1p(mean.score) - power * log.mean) / (epsilon * (epsilon - 1))
    }

  }

# part of the index that depends only on the incomes. it is the same in all the
# replicates, which compute it once. center is the logarithm of the constant that divides
# the incomes, their geometric mean without weights.
CalcGEI_Score <- function(y , epsilon) {
  x <- y
  x[which(y <= 0)] <- NA
  x <- log(x)
  center <- mean(x , na.rm = TRUE)
  x <- x - center
  x[which(y <= 0)] <- 0
  value <-
    if (epsilon == 0) x
    else if (epsilon == 1) y * x
    else if (near_zero(epsilon)) expm1(epsilon * x)
    else y * expm1((epsilon - 1) * x)
  list(center = center , value = value)
}

# contribution of a person with an income of u times the mean. the weighted mean of the
# contributions is the index.
GEI_contribution <- function(u , epsilon) {
  if (epsilon == 0) -log(u)
  else if (epsilon == 1) u * log(u)
  else if (near_zero(epsilon)) expm1(epsilon * log(u)) / (epsilon * (epsilon - 1))
  else u * expm1((epsilon - 1) * log(u)) / (epsilon * (epsilon - 1))
}

# function for linearized functions
CalcGEI_IF <-
  function(y , w , epsilon) {

    # filter observations
    w <- ifelse( y > 0 & w != 0 , w , 0 )
    y <- ifelse( w != 0 , y , 1 )

    # incomes divided by their mean. the rows that are not used have one, so that they
    # do not overflow
    N <- sum( w )
    u <- ifelse( w != 0 , y / ( sum( w * y ) / N ) , 1 )

    # index under a fixed mean
    score <- GEI_contribution(u , epsilon)
    gei <- sum( w * score ) / N

    # weighted mean of the derivatives of the contributions, times u
    slope <- epsilon * gei + if (near_zero(epsilon)) 1 / (epsilon - 1) else 1 / epsilon

    # linearized
    ifelse( w != 0 , ( score - gei - slope * ( u - 1 ) ) / N , 0 )

  }
