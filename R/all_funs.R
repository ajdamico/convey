#' Bandwidth of the kernel density estimator
#'
#' Computes the bandwidth of the densities that the linearized variables of quantiles and thresholds use, from the incomes and weights of the full sample or of a domain
#'
#' @param incvar income variable used in the estimation of the indicators
#' @param w vector of design weights
#' @param rule \code{"N"} (the default) uses the standard deviation and the estimated population size, \code{"n"} the standard deviation and the number of observations, and \code{"robust"} the smaller of the standard deviation and a multiple of the interquartile range, and the number of observations
#'
#' @details
#' The functions of this package that need the density of the incomes at a quantile or at a threshold estimate it with a Gaussian kernel. Let \eqn{y_k} be the income of person \eqn{k}, \eqn{w_k} the weight, \eqn{n} the number of observations with a weight different from zero, \eqn{\hat{N} = \sum_k w_k} the estimated population size, and \eqn{\hat{\sigma}} the estimated standard deviation of the incomes in the population. With a bandwidth \eqn{h > 0}, the density at \eqn{x} is
#' \deqn{\hat{f} ( x ) = \frac{1}{\hat{N} h \sqrt{2 \pi}} \sum_k w_k \exp \left( - \frac{( x - y_k )^2}{2 h^2} \right)}
#'
#' There are three rules for the bandwidth. With \code{rule = "N"}, it is
#' \deqn{h = \hat{\sigma} \hat{N}^{-1/5}}
#' With \code{rule = "n"}, it is
#' \deqn{h = \hat{\sigma} n^{-1/5}}
#' With \code{rule = "robust"}, let \eqn{\hat{q}_{0.25}} and \eqn{\hat{q}_{0.75}} be the estimated first and third quartiles of the incomes. The bandwidth is
#' \deqn{h = 0.9 \min \left( \hat{\sigma} , \frac{\hat{q}_{0.75} - \hat{q}_{0.25}}{1.34} \right) n^{-1/5}}
#' If the two quartiles are equal, it uses only the standard deviation.
#'
#' The first is the one of Osier (2009, eq. 42), which the other functions use by default, except \code{\link{svyrich}}. The second uses the sample size, as the rule of Silverman (1986, section 3.4.2) does, without its factor of 1.06. In a survey where each person of the sample represents many others, the first gives a much smaller bandwidth, and so a density that varies more from sample to sample: the ratio between the two is \eqn{( \hat{N} / n )^{1/5}}, which is 3.5 if each person represents about 566.
#'
#' The third is the rule that Silverman (1986, section 3.4.2) recommends. The first two are proportional to the standard deviation, which a few very large incomes can multiply. The bandwidth is then too large, the density at the center of the distribution is underestimated, and the standard errors of quantiles are too large. The ones of measures with relative thresholds can be too large or too small, because they depend on the densities at two points. The quartiles do not depend on the largest incomes, so the third rule does not have this problem. Use it for wealth, or for incomes with a heavy upper tail.
#'
#' The rule \code{"N"} is the only one that depends on the scale of the weights: if they are divided by a constant, as in files where they add up to the number of observations, \eqn{\hat{N}} is smaller and the bandwidth is larger. In a simulation with samples of 1,000 people from a lognormal distribution, the mean of the estimated variances of the poverty rate (\code{\link{svyarpr}}) was from 7\% to 14\% smaller than the variance of the estimates with weights of 1, depending on the dispersion of the incomes, and close to it with weights of 1,000. The estimates do not depend on the scale of the weights.
#'
#' In a simulation with samples of 1,000 people from a Pareto distribution with shape parameter 1.5, which has an infinite variance, the mean of the estimated variances of the richness headcount (\code{\link{svyrich}}, with a line of three medians) was 46\% larger than the variance of the estimates with \code{"N"} and weights of 1,000, about 440\% larger with \code{"n"}, and 1\% larger with \code{"robust"}. With weights of 1, \code{"N"} is equal to \code{"n"}. In lognormal distributions, the three rules had errors of about 14\% or less for this headcount, the median and the poverty rate. With \code{"robust"}, \code{svyrich} gives the rejection rates in Table 2 of Brzezinski (2014), within the error of the simulation, in samples of 1,000 and 5,000 people. This is why it is the default of \code{svyrich}. The default of the other functions is \code{"N"}, which matches the package \code{vardpoor} and the results of the previous versions.
#'
#' The argument \code{bandwidth} of the other functions accepts the name of one of these rules, or the value of \eqn{h}. It changes the standard errors of linearized designs, but not the estimates, nor the standard errors of replicate-weighted designs.
#'
#' @return value of the bandwidth
#'
#' @references Guillaume Osier (2009). Variance estimation for complex indicators
#' of poverty and inequality using linearization techniques. \emph{Survey Research Methods}, Vol.3, No.3, pp. 167-195,
#' ISSN 1864-3361, URL \url{https://ojs.ub.uni-konstanz.de/srm/article/view/369}.
#'
#' Michal Brzezinski (2014). Statistical Inference for Richness Measures. \emph{Applied Economics},
#' Vol. 46, No. 14, pp. 1599-1608, DOI \doi{10.1080/00036846.2014.880106}.
#'
#' Bernard W. Silverman (1986). \emph{Density Estimation for Statistics and Data Analysis}.
#' London: Chapman and Hall.
#'
#' @author Djalma Pessoa, Guilherme Jacob, and Anthony Damico
#' @keywords survey
#' @examples
#' # one very large income changes the bandwidth of the first two rules
#' set.seed(1)
#' y <- exp(rnorm(1000, 7, 0.8))
#' w <- rep(100, 1000)
#' rules <- c("N", "n", "robust")
#' sapply(rules, function(r) h_fun(y, w, rule = r))
#' sapply(rules, function(r) h_fun(c(y, 1e7), c(w, 100), rule = r))
#' @export
h_fun <- function(incvar, w, rule = "N") {
  if (!(rule %in% c("N" , "n" , "robust"))) stop('rule= must be "N", "n" or "robust".')
  if (rule == "robust") {
    # rows with zero weight do not count, even if the income is missing
    incvar <- incvar[w != 0]
    w <- w[w != 0]
  }
  N <- sum(w)
  # with only one income, the difference can be slightly below zero, by rounding
  sd_inc <-
    sqrt(max(sum(w * incvar * incvar) - sum(w * incvar) * sum(w * incvar) / N , 0) / N)
  if (rule == "robust") {
    # the interquartile range can be zero if many people have the same income
    quartiles <- quantile_function(incvar)(w , c(0.25 , 0.75))
    iqr <- quartiles[2] - quartiles[1]
    if (isTRUE(iqr > 0)) sd_inc <- min(sd_inc , iqr / 1.34)
    sd_inc <- 0.9 * sd_inc
  }
  h <- sd_inc / exp(0.2 * log(if (rule == "N") N else sum(w != 0)))
  h
}

#' Kernel estimate of a density
#'
#' Estimates, at a point, the density of the incomes, which is the derivative of the cumulative distribution function (cdf), or the derivative of the total income of the people up to that point.
#'
#' @param formula a formula specifying the income variable
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param x the point where the derivative is calculated, which must be one number
#' @param h value of the bandwidth, which must be positive, or the name of one of the rules of \code{\link{h_fun}}. If \code{NULL}, the default, it is the one of the rule \code{"N"}
#' @param FUN \code{"F"}, the default, for the density, which the standard errors of quantiles and poverty rates use, or \code{"big_s"} for the derivative of the total income of the people with incomes up to \code{x}, which the ones of \code{\link{svyisq}} and \code{\link{svyqsr}} use. Their formulas are in \code{\link{h_fun}} and \code{\link{svyisq}}
#' @param na.rm Should cases with missing values be dropped?
#' @param ... future expansion
#'
#' @return the value of the derivative at \code{x}
#'
#' @author Djalma Pessoa and Anthony Damico
#'
#' @keywords survey
#' @examplesIf requireNamespace("laeken", quietly = TRUE)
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

    check_one_variable(formula)
    check_one_number(x , "x")
    if (!is.null(h)) check_bandwidth(h , "h")
    design <- load_variables(design , formula)
    check_design(design , prepared = FALSE)
    incvar <- income_data(formula , design)[, 1]
    w <- as.vector(weights(design , "sampling"))
    if (na.rm) w[is.na(incvar)] <- 0
    kernel_density(incvar , w , x , h = if (is.null(h)) "N" else h , FUN = FUN)
  }

#' Cumulative distribution function of a variable at a point
#'
#' Estimate the proportion of people with a value of the variable up to \code{x}, and its standard error.
#'
#' @param formula a formula specifying the income variable
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param x the point where the cdf is calculated, which must be one number
#' @param na.rm Should cases with missing values be dropped?
#' @param ... future expansion
#'
#' @section Formulas:
#' Let \eqn{y_k} be the value of person \eqn{k}, \eqn{w_k} the sampling weight, which is zero outside the domain, \eqn{\hat{N} = \sum_k w_k} the estimated population size, and \eqn{A_k} an indicator that is 1 if \eqn{y_k \leq x} and 0 otherwise. The estimator is
#' \deqn{\hat{F} ( x ) = \frac{1}{\hat{N}} \sum_k w_k A_k}
#' and its linearized variable, in the domain, is
#' \deqn{z_k = \frac{A_k - \hat{F} ( x )}{\hat{N}}}
#'
#' @return Object of class \code{cvystat}, and also \code{svystat} or, in replicate-weighted designs, \code{svrepstat}: the estimate, without a name, with the attributes \code{var}, its variance, and \code{statistic}, the name of the statistic. The functions \code{coef}, \code{SE}, \code{vcov} and \code{confint} work on it.
#'
#' @author Djalma Pessoa and Anthony Damico
#'
#' @seealso \code{\link{svyarpr}}
#'
#' @references Guillaume Osier (2009). Variance estimation for complex indicators
#'of poverty and inequality using linearization techniques. \emph{Survey Research Methods}, Vol.3, No.3, pp. 167-195,
#' ISSN 1864-3361, URL \url{https://ojs.ub.uni-konstanz.de/srm/article/view/369}.

#'Jean-Claude Deville (1999). Variance estimation for complex statistics and estimators:
#' linearization and residual techniques. Survey Methodology, 25, 193-203,
#' URL \url{https://www150.statcan.gc.ca/n1/en/catalogue/12-001-X19990024882}.
#'
#' @keywords survey
#' @examplesIf requireNamespace("laeken", quietly = TRUE)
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
  check_one_variable(formula)
  check_one_number(x , "x")
  design <- load_variables(design , formula)
  check_design(design , prepared = FALSE)
  incvar <- income_data(formula , design)[, 1]
  w <- as.vector(weights(design , "sampling"))
  missings <- na.rm & is.na(incvar)
  w[missings] <- 0
  y <- incvar
  incvar[w == 0] <- 0

  N <- sum(w)
  value <- if (N == 0) NA_real_ else sum((incvar <= x) * w) / N
  lin <- ifelse(w != 0 , ((incvar <= x) - value) / N , 0)

  rval <- value
  if (inherits(design , "svyrep.design")) {
    rows <- which(replicate_rows(design , w , missings))
    below <- y[rows] <= x
    qq <- replicate_estimates(design , w , rows , function(wi) weighted_total(below , wi) / sum(wi))
    # it is missing if a replicate cannot be computed
    variance <-
      if (anyNA(qq)) matrix(NA_real_)
      else as.matrix(survey::svrVar(qq , design$scale , design$rscales , mse = design$mse , coef = value))
    class(rval) <- c("cvystat" , "svrepstat")
  } else {
    variance <- linearized_variance(lin * w , design)
    class(rval) <- c("cvystat" , "svystat")
  }
  # nobody in the domain
  if (is.na(value)) variance[] <- NA_real_
  attr(rval, "lin") <- lin
  attr(rval, "var") <- variance
  attr(rval, "statistic") <- "cdf"
  rval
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
  attr(object, "hampel") <- NULL
  attr(object, "rif") <- NULL
  attr(object, "index") <- NULL
  attr(object, "quantile") <- NULL
  attr(object, "epsilon") <- NULL
  attr(object, "group") <- NULL
  attr(object, "thresh") <- NULL
  attr(object, "dimensions") <- NULL
  attr(object, "parameters") <- NULL
  attr(object, "extra") <- NULL
  attr(object, "components") <- NULL
  unclass(object)
}
