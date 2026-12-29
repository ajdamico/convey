#' linearized variables, influence functions and shared conventions
#'
#' What the functions of the convey package have in common: the scales in which they return the linearized variables, several variables in one call, the designs that need \code{\link{convey_prep}}, and the bandwidth of the densities.
#'
#' @section Linearized variables and influence functions:
#' Let \eqn{w_k} be the sampling weight of person \eqn{k}, which is zero outside the domain, \eqn{\hat{N} = \sum_k w_k} the estimated population size of the domain, and \eqn{\hat{\theta}} the estimate. The linearized variable \eqn{z_k} (Deville, 1999) is the derivative of the estimate with respect to the weight of person \eqn{k}. The variance of \eqn{\hat{\theta}} is approximated by the variance of the estimated total \eqn{\sum_k w_k z_k}.
#'
#' The argument \code{return.if} chooses what is returned, in an attribute with the name of the choice:
#' \describe{
#' \item{\code{"none"}}{nothing (the default).}
#' \item{\code{"linearized"}}{\eqn{z_k}. The same as \code{linearized = TRUE}.}
#' \item{\code{"influence"}}{\eqn{w_k z_k}, the part of each row in the estimated total. The same as \code{influence = TRUE}.}
#' \item{\code{"hampel"}}{\eqn{\hat{N} z_k}, the influence function of Hampel (1974).}
#' \item{\code{"rif"}}{\eqn{\hat{\theta} + \hat{N} z_k}, the recentered influence function of Firpo, Fortin and Lemieux (2009), the dependent variable of their regressions.}
#' }
#'
#' The attribute is a matrix with one row for each row of the design and one column for each estimate. Rows outside the domain have zeros, except in measures with a relative threshold: the threshold is estimated from the full sample, so \eqn{z_k} is not zero for people outside the domain. For them, \eqn{w_k} in \code{"influence"} is the weight of the full sample, and \code{"rif"} does not add \eqn{\hat{\theta}}. With \code{na.rm = TRUE}, rows of the domain that are dropped have zeros in the first two scales, as they do not count in the variance, and \code{NA} in the last two, so that a regression drops them too.
#'
#' The attribute \code{index} tells which row of the data each row of the matrix is. After \code{\link{convey_prep}}, it is the position of the row. In a design without \code{convey_prep}, whose domains may have only a part of the rows, it is the name of the row, which is its position only if the data were not sorted or filtered before the design was created. If the names are not numbers, it is the position in the design.
#'
#' Some measures always return the attribute \code{lin} too, for the other functions of the package. Use \code{return.if} in its place.
#'
#' If nobody is in the domain, the estimate and its standard error are missing. \code{\link{svyrmir}} stops, because it needs people in the two age groups.
#'
#' The weighted mean of the recentered influence function is the estimate. For the Gini coefficient with the default estimator, \code{"osier"}, the difference is \eqn{1 / \hat{N}}. For quantiles, and measures that depend on one, such as the ones with a threshold relative to the median, the mean is close to the estimate but not equal, because the share of the population up to the estimated median is not exactly one half. With a relative threshold in a domain, the mean must include the rows outside the domain: the sum over all rows, with the weights of the full sample, divided by \eqn{\hat{N}}.
#'
#' \code{\link{svyisq}} estimates a total, which grows with the population. Its influence function takes \eqn{\hat{N}} as known: \eqn{\hat{N} z_k - \hat{\theta}} in \code{"hampel"}, and \eqn{\hat{N} z_k} in \code{"rif"}.
#'
#' \code{return.if} also works in replicate-weighted designs, where \code{influence = TRUE} is ignored. The variance of these designs comes from the replicates, not from the linearized variables.
#'
#' @section Several variables:
#' \code{formula} accepts several variables, such as \code{~ y1 + y2}. The result has one estimate for each variable (or one curve, in \code{\link{svylorenz}}), and the covariances between them, which \code{\link[survey]{svycontrast}} uses to compute the standard error of a difference. Each estimate and each standard error is the one of the call with that variable alone. With \code{na.rm = TRUE}, each variable drops only its own missing values. The design effects are the ones of each estimate: the elements outside the diagonal of the attribute \code{deff} are missing. The decompositions (\code{\link{svyfgtdec}}, \code{\link{svygeidec}}, \code{\link{svyjdivdec}} and \code{\link{svywattsdec}}) accept only one variable.
#'
#' @section Designs that need convey_prep:
#' A relative threshold, such as 60\% of the median income, is estimated from the full sample, also when the poverty rate is the one of a domain. A survey design object does not tell whether its rows are the full sample or only a domain, so the functions that use a relative threshold stop with an error if \code{\link{convey_prep}} was not run: \code{\link{svyarpt}}, \code{\link{svyarpr}}, \code{\link{svypoormed}}, \code{\link{svyrmpg}}, and \code{\link{svyfgt}}, \code{\link{svyfgtdec}}, \code{\link{svywatts}}, \code{\link{svywattsdec}} and \code{\link{svyrich}} with \code{type_thresh = "relq"} or \code{"relm"}. \code{\link{svyafc}} and \code{\link{svyafcdec}} always need it. All other measures, including the ones with an absolute threshold, need only the domain, and work on any design.
#'
#' It is still a good practice to run \code{convey_prep} in every design, right after \code{svydesign} or \code{svrepdesign} or, if the weights are calibrated, right after the calibration. The covariances between the domains of \code{\link{svyby.convey.design}} in linearized designs need it. The design effect of a measure with an absolute threshold in a domain is slightly different without \code{convey_prep}: it compares the variance with the one of a simple random sample of all the rows of the design, and the \code{survey} package drops the rows outside the domain from some designs.
#'
#' @section Bandwidth:
#' Quantiles and relative thresholds need an estimate of the density of the incomes at a point, which depends on a bandwidth. See \code{\link{h_fun}} for the formula of the density and of the three rules, and for when to use the robust one. The default is \code{"N"}, except in \code{\link{svyrich}}, where it is \code{"robust"}. The rule \code{"N"} depends on the sum of the weights, so the standard errors of linearized designs change if all the weights are multiplied by a constant.
#'
#' @section Incomes with many equal values:
#' The standard errors of linearized designs that use a density suppose that few people have the same income. This is the case of quantiles, of relative thresholds, and of the measures that depend on them. If incomes are rounded to large units, many people can have an income equal to the quantile or to the threshold, or close to it, and the estimate jumps between a few values from sample to sample. The standard errors can then be much too small or too large, and larger samples do not correct it. In simulations with lognormal incomes rounded to a unit of 5\% of the median, and samples of 5,000 people, the mean of the estimated variances of the poverty rate (\code{\link{svyarpr}}) was from about 20\% to 60\% smaller than the variance of the estimates, depending on the dispersion of the incomes. For the median, it was from about 20\% smaller to five times as large. For \code{\link{svywatts}} with a threshold relative to the median, the errors were smaller, of 12\% or less. With a relative threshold, the same can happen to the proportion of poor or of rich people. A replicate-weighted design does not use a density, so a large difference between the standard errors of the two designs is a sign of this problem.
#'
#' @section Experimental features:
#' The functions of this package reproduce published values, or have estimators and variances that are equal to the formulas of a paper or to functions of measures that reproduce published values. What does not is experimental: \code{strict = TRUE}, and any \code{bandwidth} other than \code{"N"}, except \code{"robust"} in \code{\link{svyrich}}. The ones of \code{\link{svyafc}}, where \code{strict = TRUE} is the definition of the measure, are in its help page. It does not mean that the results are wrong. Each call that uses one of these options gives a warning of class \code{convey_experimental}, and \code{\link{svyby.convey.design}} gives it once for all the domains. To hide these warnings, and no others, use \code{suppressWarnings(svyarpr(...), classes = "convey_experimental")}.
#'
#' @references Jean-Claude Deville (1999). Variance estimation for complex statistics and estimators:
#' linearization and residual techniques. Survey Methodology, 25, 193-203,
#' URL \url{https://www150.statcan.gc.ca/n1/en/catalogue/12-001-X19990024882}.
#'
#' Sergio Firpo, Nicole M. Fortin and Thomas Lemieux (2009). Unconditional quantile regressions.
#' \emph{Econometrica}, Vol. 77, No. 3, pp. 953-973. DOI \doi{10.3982/ECTA6822}
#'
#' Frank R. Hampel (1974). The influence curve and its role in robust estimation.
#' \emph{Journal of the American Statistical Association}, Vol. 69, No. 346, pp. 383-393.
#' DOI \doi{10.1080/01621459.1974.10482962}
#'
#' @author Djalma Pessoa, Guilherme Jacob, and Anthony Damico
#'
#' @seealso \code{\link{convey_prep}}, \code{\link{h_fun}}
#'
#' @keywords survey
#'
#' @examplesIf requireNamespace("laeken", quietly = TRUE)
#' library(survey)
#' library(laeken)
#' data(eusilc) ; names( eusilc ) <- tolower( names( eusilc ) )
#'
#' des_eusilc <- svydesign( ids = ~rb030 , strata = ~db040 ,  weights = ~rb050 , data = eusilc )
#' des_eusilc <- convey_prep( des_eusilc )
#'
#' # recentered influence function of the gini coefficient
#' gini_eusilc <- svygini( ~ eqincome , des_eusilc , return.if = "rif" )
#' des_eusilc <- update( des_eusilc , rif = as.vector( attr( gini_eusilc , "rif" ) ) )
#'
#' # its mean is the estimate, with the same standard error
#' svymean( ~ rif , des_eusilc )
#' gini_eusilc
#'
#' # recentered influence function regression
#' summary( svyglm( rif ~ rb090 + age , des_eusilc ) )
#'
#' # difference between the gini coefficients of two variables
#' ginis <- svygini( ~ eqincome + py010n , des_eusilc , na.rm = TRUE )
#' ginis
#' svycontrast( ginis , c( eqincome = 1 , py010n = -1 ) )
#'
#' @name linearized_variables
NULL
