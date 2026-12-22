#'Computes the bandwidth needed to compute the derivative of the cdf function
#'
#'Using the whole sample, computes the bandwith used to get the linearized variable
#'
#' @param incvar income variable used in the estimation of the indicators
#' @param w vector of design weights
#' @return value of the bandwidth
#' @author Djalma Pessoa, Guilherme Jacob, and Anthony Damico
#' @keywords survey
#' @export
h_fun <- function(incvar, w) {
  N <- sum(w)
  sd_inc <-
    sqrt((sum(w * incvar * incvar) - sum(w * incvar) * sum(w * incvar) / N) /
           N)
  h <- sd_inc / exp(0.2 * log(sum(w)))
  h
}

#'Estimate the derivative of the cdf function using kernel estimator
#'
#'computes the derivative of a function in a point using kernel estimation
#'
#' @param formula a formula specifying the income variable
#' @param design a design object of class \code{survey.design} from the \code{survey} library.
#' @param x the point where the derivative is calculated
#' @param h value of the bandwidth based on the whole sample
#' @param FUN if \code{F} estimates the derivative of the cdf function; if \code{big_s} estimates the derivative of total in the tails of the distribution
#' @param na.rm Should cases with missing values be dropped?
#' @param ... future expansion
#'
#' @return the value of the derivative at \code{x}
#'
#' @author Djalma Pessoa and Anthony Damico
#'
#' @keywords survey
#' @examples
#' library(laeken)
#' data(eusilc) ; names( eusilc ) <- tolower( names( eusilc ) )
#' library(survey)
#' des_eusilc <- svydesign(ids = ~rb030, strata =~db040,  weights = ~rb050, data = eusilc)
#' des_eusilc <- convey_prep( des_eusilc )
#' densfun (~eqincome, design=des_eusilc, 10000, FUN="F" )
#' # linearized design using a variable with missings
#' densfun ( ~ py010n , design = des_eusilc, 10000, FUN="F" )
#' densfun ( ~ py010n , design = des_eusilc , 10000,FUN="F", na.rm = TRUE )
#'
#' @export
densfun <-
  function(formula,
           design,
           x,
           h = NULL,
           FUN = "F" ,
           na.rm = FALSE,
           ...) {
    if (!(FUN %in% c("F" , "big_s")))
      stop("valid choices for `FUN=` are 'F' and 'big_s'")

    check_design(design , prepared = FALSE)
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]
    w <- as.vector(weights(design , "sampling"))
    if (na.rm) w[is.na(incvar)] <- 0
    kernel_density(incvar , w , x , h = h , FUN = FUN)
  }

#' Linearization of the cumulative distribution function (cdf) of a variable
#'
#' Computes the linearized variable of the cdf function in a point.
#'
#' @param formula a formula specifying the income variable
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param x the point where the cdf is calculated
#' @param na.rm Should cases with missing values be dropped?
#' @param ... future expansion
#'
#' @return Object of class "\code{cvystat}", which are vectors with a "\code{var}" attribute giving the variance and a "\code{statistic}" attribute giving the name of the statistic.
#'
#' @author Djalma Pessoa and Anthony Damico
#'
#' @seealso \code{\link{svyarpr}}
#'
#' @references Guillaume Osier (2009). Variance estimation for complex indicators
#'of poverty and inequality. \emph{Journal of the European Survey Research
#' Association}, Vol.3, No.3, pp. 167-195,
#' ISSN 1864-3361, URL \url{https://ojs.ub.uni-konstanz.de/srm/article/view/369}.

#'Jean-Claude Deville (1999). Variance estimation for complex statistics and estimators:
#' linearization and residual techniques. Survey Methodology, 25, 193-203,
#' URL \url{https://www150.statcan.gc.ca/n1/en/catalogue/12-001-X19990024882}.
#'
#' @keywords survey
#' @examples
#' library(laeken)
#' data(eusilc) ; names( eusilc ) <- tolower( names( eusilc ) )
#' library(survey)
#' des_eusilc <- svydesign(ids = ~rb030, strata =~db040,  weights = ~rb050, data = eusilc)
#' des_eusilc <- convey_prep( des_eusilc )
#' icdf(~eqincome, design=des_eusilc, 10000 )
#' # linearized design using a variable with missings
#' icdf( ~ py010n , design = des_eusilc, 10000 )
#' icdf( ~ py010n , design = des_eusilc , 10000, na.rm = TRUE )
#' @export
icdf <- function(formula, design, x, na.rm = FALSE, ...) {
  check_design(design , prepared = FALSE)
  incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]
  w <- as.vector(weights(design , "sampling"))
  if (na.rm) w[is.na(incvar)] <- 0
  incvar[w == 0] <- 0

  N <- sum(w)
  value <- sum((incvar <= x) * w) / N
  lin <- ifelse(w != 0 , ((incvar <= x) - value) / N , 0)

  rval <- value
  variance <- survey::svyrecvar(
    lin * w,
    design$cluster,
    design$strata,
    design$fpc,
    postStrata = design$postStrata
  )
  class(rval) <- c("cvystat" , "svystat")
  attr(rval, "lin") <- lin
  attr(rval, "var") <- variance
  attr(rval, "statistic") <- "cdf"
  rval
}


# Function U from Jenkins & Biewen:
U_fn <-
  function(x, weights, gamma) {
    x <- x[weights != 0]

    weights <- weights[weights != 0]

    sum(weights * x ^ gamma)
  }

# cvystat print method
#' @importFrom survey deff
#' @method print cvystat
#' @export
print.cvystat <- function(x, ...) {

  if ( inherits( x , "svrepstat" ) & is.list(x)) {
    x <- x[[1]]
  }

  vv <- attr(x, "var")

  if (attr(x, "statistic") %in% c("alkire-foster", "bourguignon-chakravarty", "bourguignon")) {
    statistic <- attr(x, "statistic")
    m <-
      matrix(
        data = c(x[1] , sqrt(vv)) ,
        ncol = 2,
        dimnames = list(NULL, c(statistic, "SE"))
      )

    return(printCoefmat(m))
  }

  if (is.matrix(vv)) {
    m <- cbind(x, sqrt(diag(vv)))
  } else {
    m <- cbind(x, sqrt(vv))
  }

  hasdeff <- !is.null(attr(x, "deff"))
  if (hasdeff) {
    m <- cbind(m, survey::deff(x))
    colnames(m) <- c(attr(x, "statistic"), "SE", "DEff")
  } else {
    colnames(m) <- c(attr(x, "statistic"), "SE")
  }

  printCoefmat(m)

}


# cvystat vcov method
#' @export
vcov.cvystat <- function (object, ...)
{
  if ( inherits( object , "svrepstat" ) & is.list( object )) object <- object[[1]]
  as.matrix(attr(object, "var"))
}


# cvystat coef method
#' @export
coef.cvystat <- function(object, ...) {
  if (is.list(object))
    object <- object[[1]]
  attr(object, "statistic") <- NULL
  attr(object, "deff") <- NULL
  attr(object, "var") <- NULL
  attr(object, "lin") <- NULL
  attr(object, "linearized") <- NULL
  attr(object, "influence") <- NULL
  attr(object, "index") <- NULL
  attr(object, "quantile") <- NULL
  attr(object, "epsilon") <- NULL
  attr(object, "dimensions") <- NULL
  attr(object, "parameters") <- NULL
  attr(object, "extra") <- NULL
  attr(object, "components") <- NULL
  unclass(object)
}




# cvydstat print method
#' @method print cvydstat
#' @export
print.cvydstat <- function(x, ...) {
  vv <- attr(x, "var")

  m <- matrix(x[[1]], nrow = 1)
  m <- rbind(m , matrix(sqrt(diag(vv)), nrow = 1))

  if (grepl("watts index decomposition|fgt.* decomposition",
            attr(x , "statistic"))) {
    dimnames(m) <- list(c("coef", "SE"), names(coef(x)))
  } else {
    dimnames(m) <-
      list(c("coef", "SE"), c("total", "within", "between"))
  }

  printCoefmat(m, digits = 5)

}

# cvydstat vcov method
#' @method vcov cvydstat
#' @export
vcov.cvydstat <- function (object, ...)
{
  as.matrix(attr(object, "var"))
}

# cvydstat coef method
#' @method coef cvydstat
#' @export
coef.cvydstat <- function(object, ...) {
  object[[1]]

}

# cvydstat SE method
#' @importFrom survey SE
#' @export
SE.cvydstat <- function (object, ...) {
  vv <- as.matrix(attr(object, "var"))
  if (!is.null(dim(object)) && length(object) == length(vv))
    sqrt(vv)
  else
    sqrt(diag(vv))
}
