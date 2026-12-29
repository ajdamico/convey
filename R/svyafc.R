#' Alkire-Foster multidimensional poverty measures
#'
#' Estimates the poverty rate, the intensity and the index of the Alkire-Foster class, or of other counting measures.
#'
#' @param formula a formula with the dimensions, as given by \code{formula(md)}, which \code{\link{svyby.convey.design}} needs. In other calls, the object created by \code{\link{multidimensional}} can take its place, such as in \code{svyafc(md, design)}. The formula is optional if \code{md} is given by name.
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library, prepared with \code{\link{convey_prep}}.
#' @param md the object created by \code{\link{multidimensional}}, with the dimensions, their thresholds and their weights
#' @param k the poverty cutoff, or several, in the same unit as the weights: a person is poor if the weights of the dimensions in which they are deprived add up to \code{k} or more. If it is \code{NA}, the default, the one of \code{md} is used. If that one is also \code{NA}, there is a warning, and \code{k = 0}.
#' @param g the power of the normalized gaps. If \code{g = 0}, the index is the adjusted headcount ratio, \eqn{M_0}; if \code{g = 1}, the adjusted poverty gap, \eqn{M_1}; if \code{g = 2}, the adjusted squared gap, \eqn{M_2}. Only \code{g = 0} accepts dimensions that are not numeric.
#' @param na.rm what to do with people with a missing dimension: \code{"keep"} (or \code{FALSE}), \code{"omit"} (or \code{TRUE}) or \code{"not deprived"}. If it is \code{NA}, the default, the choice of \code{md} is used. See the section \emph{Missing values}.
#' @param count_fun a function of the count of deprivations, as a share of the total weight, from 0 to 1. It replaces \code{g}, and must give 0 for a count of 0. See the details for functions with a step.
#' @param deff Return the design effect (see \code{survey::svymean})
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation has no effect on the estimate.
#' @param influence Should a matrix of (weighted) influence functions be returned? (for compatibility with \code{\link[survey]{svyby}}). Only for linearized designs.
#' @param return.replicates Return the replicate estimates?
#' @param return.if scale of the linearized variables to return in an attribute: \code{"none"}, \code{"linearized"}, \code{"influence"}, \code{"hampel"} or \code{"rif"} (see \code{\link{linearized_variables}})
#' @param bandwidth bandwidth of the density of the variables with a relative threshold: a rule of \code{\link{h_fun}} or a number. It changes only the standard errors of linearized designs.
#' @param x an object returned by \code{svyafc}
#' @param ... in \code{plot}, arguments of the graph. Not used in the other methods.
#'
#' @details
#' You must run the \code{\link{convey_prep}} function on your survey design object immediately after creating it with the \code{svydesign} or \code{svrepdesign} function, also if all the thresholds are absolute.
#'
#' With \code{k = 0}, a person is poor if deprived in at least one dimension. With many dimensions, almost everyone can be poor by this rule. See \code{\link{summary.multidimensional}} for the results with other values.
#'
#' A person exactly at the threshold of a numeric dimension is not deprived, as in Alkire and Foster (2011), but \code{\link{svyfgt}} counts them as poor by default. See \code{strict} in \code{\link{multidimensional}}.
#'
#' A \code{count_fun} with a step, such as \code{function(c) c >= 1/3}, needs shares without rounding errors. They have none if all the weights are multiples of the same fraction, 1, 1/2, 1/3 and so on up to 1/1000, as with weights of 2, 0.25 or 1/18. With other weights, such as 0.1234567, a share can be slightly below the step, and people at it can be left out: write it as \code{c >= 1/3 - 1e-9}. A step at 1, for the people deprived in all the dimensions, works with any weights, and \code{k} already allows for this rounding.
#'
#' If nobody is poor in the domain, the poverty rate and the index are 0. The intensity is a mean among the poor, so it does not exist: it is \code{NA}, with a warning. In a replicate-weighted design, nobody may be poor in some of the replicates. These replicates use the estimate of the intensity in the sample, and a message says how many they are. If an estimate is missing in the sample, its replicates are zeros without a meaning.
#'
#' In \code{\link{svyby.convey.design}}, relative thresholds, weights and blocks are the same in all the domains. For thresholds that differ by group, use a variable of the design, such as \code{income = ~ z}.
#'
#' @section Formulas:
#' In this page, \eqn{i} is a person and \eqn{k} is the poverty cutoff. In the pages of the other measures, \eqn{k} is a person.
#'
#' Let \eqn{w_i} be the sampling weight of person \eqn{i}, which is zero outside the domain, \eqn{\hat{N} = \sum_i w_i}, \eqn{\omega_j} the weight of dimension \eqn{j}, \eqn{\Omega = \sum_j \omega_j}, and \eqn{d_{ij}} an indicator that is 1 if the person is deprived in the dimension. The count of person \eqn{i}, as a share of the total weight, is \eqn{c_i = \sum_j \omega_j d_{ij} / \Omega}. The indicator \eqn{\rho_i} is 1 if the person is poor (\eqn{\Omega c_i \geq k} or, with \eqn{k = 0}, \eqn{c_i > 0}). The estimators are
#' \deqn{\hat{H} = \frac{1}{\hat{N}} \sum_i w_i \rho_i , \qquad \hat{A} = \frac{\sum_i w_i \rho_i c_i}{\sum_i w_i \rho_i} , \qquad \hat{M} = \frac{1}{\hat{N}} \sum_i w_i \rho_i s_i}
#' where \eqn{s_i = c_i} if \code{g = 0}, so that \eqn{\hat{M}_0 = \hat{H} \hat{A}}. With \eqn{g > 0}, let \eqn{y_{ij}} be the value of the dimension and \eqn{t_j} its threshold: \eqn{s_i = \sum_j \omega_j d_{ij} [ ( t_j - y_{ij} ) / t_j ]^g / \Omega}. With \code{count_fun}, \eqn{s_i = f ( c_i )}. The index is equal to \eqn{\hat{H} \hat{A}} only in the first case.
#'
#' If the thresholds are absolute, the linearized variables of \eqn{\hat{H}} and \eqn{\hat{M}} are the ones of means, such as \eqn{z_i = ( \rho_i - \hat{H} ) / \hat{N}} in the domain and 0 outside it. The one of \eqn{\hat{A}} is the one of a ratio.
#'
#' A relative threshold \eqn{t_j} has its own linearized variable, \eqn{z_i^{t_j}}, computed from the full sample (see \code{\link{svyfgt}}). Let \eqn{\hat{\theta} = \sum_i w_i h_i / \hat{N}} be one of the means above. For each of these thresholds, its linearized variable has one more term, \eqn{\hat{\theta}'_j z_i^{t_j}}, with
#' \deqn{\hat{\theta}'_j = \frac{1}{\hat{N} b \sqrt{2 \pi}} \sum_i w_i \exp \left( - \frac{( t_j - y_{ij} )^2}{2 b^2} \right) \Delta_{ij} + \frac{1}{\hat{N}} \sum_i w_i \frac{\partial h_i}{\partial t_j}}
#' where \eqn{b} is the bandwidth and \eqn{\Delta_{ij}} is the change in \eqn{h_i} when person \eqn{i}, with the other dimensions as they are, becomes deprived in dimension \eqn{j} with a gap of zero. This change includes becoming poor. The second sum is zero unless \eqn{g > 0}. With one dimension, \eqn{\hat{H}} and its variance are the ones of \code{\link{svyarpr}} with the same \code{strict}. In replicate-weighted designs, the thresholds are estimated again in each replicate.
#'
#' @section Missing values:
#' Each choice assumes something about the people with a missing dimension. \code{"omit"} assumes that they are like the others: if poor people have more missing values, the poverty rate is underestimated. \code{"not deprived"} gives the lowest poverty rate and index that the missing values allow. The comparison between the two shows how much the missing values matter. Alkire and others (2015, section 7.2.5) discuss the choices, and \code{\link{summary.multidimensional}} counts the missing values. Except with \code{"keep"}, \code{print} shows how many people had a missing dimension.
#'
#' A relative threshold uses everyone with a known value of its variable, also people that are left out because another dimension is missing.
#'
#' @section Experimental features:
#' These were not matched with a published result, and give a warning of class \code{convey_experimental}: relative thresholds, dimensions with \code{strict = FALSE}, any \code{bandwidth} other than \code{"N"}, and \code{count_fun} with \code{k} above 0. See \code{\link{linearized_variables}}.
#'
#' The other estimators reproduce the examples of Alkire and others (2015, box 5.5 and table 5.6), and, in simple random samples, the standard errors of the poverty rate and of the intensity are equal to their formulas (equations 8.14 and 8.17), if the variances and the covariance in equation 8.17 have the same denominator. As printed, it mixes \eqn{n}, the number of people in the sample, and \eqn{n - 1}. The variance of the index is their equation 8.11 times \eqn{( n - 1 ) / n}: the equation divides by \eqn{n - 1} twice, and this function by \eqn{n} and by \eqn{n - 1}, the usual variance of a mean.
#'
#' @inheritSection linearized_variables Linearized variables and influence functions
#' @inheritSection linearized_variables Incomes with many equal values
#'
#' @return Object of class "\code{cvystat}", with three estimates for each \code{k}: the poverty rate, \code{H}, the intensity, \code{A}, which is the mean count of the poor as a share of the total weight, and the index, \code{M0}, \code{M1}, \code{M2} or, with \code{count_fun}, \code{index}. With several values of \code{k}, the names have the value, such as \code{H_1}. The "\code{var}" attribute has the covariances between the estimates. The attribute "\code{dimensions}" has a table with the dimensions and the thresholds, "\code{parameters}" the values of the arguments, and "\code{extra}" the counts of missing values.
#'
#' @author Guilherme Jacob, Djalma Pessoa, and Anthony Damico
#'
#' @seealso \code{\link{multidimensional}}, \code{\link{summary.multidimensional}}, \code{\link{svyfgt}}
#'
#' @references Sabina Alkire and James Foster (2011). Counting and multidimensional poverty measurement.
#' \emph{Journal of Public Economics}, Vol. 95, No. 7-8, pp. 476-487. DOI \doi{10.1016/j.jpubeco.2010.11.006}
#'
#' Sabina Alkire, James Foster, Suman Seth, Maria Emma Santos, Jose Manuel Roche and Paola Ballon (2015).
#' \emph{Multidimensional Poverty Measurement and Analysis}. Oxford: Oxford University Press.
#'
#' Satya R. Chakravarty and Conchita D'Ambrosio (2006). The measurement of social exclusion.
#' \emph{Review of Income and Wealth}, Vol. 52, No. 3, pp. 377-398.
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
#' des_eusilc <- convey_prep( des_eusilc )
#'
#' # income, housing allowance and citizenship
#' md <-
#'   multidimensional(
#'     list( eqincome = 12000 , hy050n = 500 , pb220a = list( deprived = c( "EU" , "Other" ) ) ) ,
#'     na.rm = "omit"
#'   )
#'
#' # poor if deprived in at least two dimensions
#' afc <- svyafc( md , des_eusilc , k = 2 )
#' afc
#' vcov( afc )
#'
#' # several cutoffs
#' afc_k <- svyafc( md , des_eusilc , k = 1:3 )
#' afc_k
#' plot( afc_k )
#'
#' # men and women, and the difference between their intensities
#' afc_sex <- svyby( formula( md ) , ~ rb090 , des_eusilc , svyafc , md = md , k = 2 , covmat = TRUE )
#' afc_sex
#' svycontrast( afc_sex , c( "male:A" = -1 , "female:A" = 1 ) )
#'
#' # an index with a convex function of the count
#' svyafc( md , des_eusilc , k = 0 , count_fun = function( c ) ( exp( c ) - 1 ) / ( exp( 1 ) - 1 ) )
#'
#' # replicate-weighted design
#' des_eusilc_rep <- as.svrepdesign( des_eusilc , type = "bootstrap" )
#' des_eusilc_rep <- convey_prep( des_eusilc_rep )
#' svyafc( md , des_eusilc_rep , k = 2 )
#'
#' \dontrun{
#'
#' # relative threshold
#' md <- update( md , eqincome = list( type_thresh = "relq" , percent = .6 ) )
#' svyafc( md , des_eusilc , k = 2 )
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
#' dbd_eusilc <- convey_prep( dbd_eusilc )
#'
#' svyafc( md , dbd_eusilc , k = 2 )
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @export
svyafc <- function(formula , design , ...) {
  old <- intersect(names(list(...)) , c("cutoffs" , "dimw"))
  if (length(old) > 0)
    stop(
      "svyafc() no longer has " , paste0(old , "=" , collapse = " and ") ,
      ". create an object with the thresholds and the weights with multidimensional(), and use it in md=. see ?multidimensional."
    )
  UseMethod("svyafc" , design)
}

#' @rdname svyafc
#' @export
svyafc.survey.design <-
  function(formula ,
           design ,
           md ,
           k = NA ,
           g = 0 ,
           na.rm = NA ,
           count_fun = NULL ,
           deff = FALSE ,
           linearized = FALSE ,
           influence = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           bandwidth = "N" ,
           ...) {
    # check the arguments and the design, and find who is deprived
    return.if <- match.arg(return.if)
    check_bandwidth(bandwidth)
    md <- formula_dimensions(formula , if (missing(md)) NULL else md)
    afc <- afc_setup(md , design , k , g , na.rm , count_fun , bandwidth)

    # point estimates and linearized variables
    means <- afc_means(afc$values , afc$w[afc$rows])
    estimate <- afc_estimates(means)
    lin <- afc_linearized(afc , means , bandwidth)
    dimnames(lin) <- list(rownames(design$variables) , afc$labels)
    estimate <- afc_check_estimates(estimate , afc)
    wf <- afc$wf

    # compute variance. it is missing if the estimate cannot be computed
    valid <- colSums(!is.finite(lin * wf)) == 0 & !is.na(estimate)
    variance <- matrix(NA_real_ , length(estimate) , length(estimate) , dimnames = list(afc$labels , afc$labels))
    if (any(valid))
      variance[valid , valid] <-
        linearized_variance((lin * wf)[, valid , drop = FALSE] , design)
    variance[is.nan(variance)] <- NA

    # build result object
    rval <- afc_result(estimate , variance , afc , "svystat")
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * wf
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , afc$w , estimate , return.if , design , wf)
    if (linearized || influence || return.if != "none") attr(rval , "index") <- as.numeric(seq_len(nrow(lin)))
    if (is.character(deff) || deff)
      attr(rval , "deff") <- variance / srs_variance(lin , wf , replace = identical(deff , "replace"))

    rval
  }

#' @rdname svyafc
#' @export
svyafc.svyrep.design <-
  function(formula ,
           design ,
           md ,
           k = NA ,
           g = 0 ,
           na.rm = NA ,
           count_fun = NULL ,
           deff = FALSE ,
           linearized = FALSE ,
           return.replicates = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           bandwidth = "N" ,
           ...) {
    # check the arguments and the design, and find who is deprived
    return.if <- match.arg(return.if)
    check_bandwidth(bandwidth)
    md <- formula_dimensions(formula , if (missing(md)) NULL else md)
    afc <- afc_setup(md , design , k , g , na.rm , count_fun , bandwidth)

    # point estimates and replicates
    means <- afc_means(afc$values , afc$w[afc$rows])
    estimate <- afc_check_estimates(afc_estimates(means) , afc)
    qq <- afc_replicates(afc , design , estimate)

    # compute variance. it is missing if a replicate cannot be computed
    valid <- colSums(is.na(qq)) == 0 & !is.na(estimate)
    variance <- matrix(NA_real_ , length(estimate) , length(estimate) , dimnames = list(afc$labels , afc$labels))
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
      lin <- afc_linearized(afc , means , bandwidth)
      dimnames(lin) <- list(rownames(design$variables) , afc$labels)
    }

    # build result object
    rval <- afc_result(estimate , variance , afc , "svrepstat")
    if (linearized) attr(rval , "linearized") <- lin
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , afc$w , estimate , return.if , design , afc$wf)
    if (linearized || return.if != "none") attr(rval , "index") <- as.numeric(seq_len(nrow(lin)))

    # keep replicates
    if (return.replicates) {
      attr(qq , "scale") <- design$scale
      attr(qq , "rscales") <- design$rscales
      attr(qq , "mse") <- design$mse
      result.class <- class(rval)
      rval <- list(mean = rval , replicates = qq)
      class(rval) <- result.class
    }

    # add design effect estimate
    if (is.character(deff) || deff)
      attr(rval , "deff") <- variance / srs_variance(lin , afc$wf , replace = identical(deff , "replace"))

    rval
  }

#' @rdname svyafc
#' @export
svyafc.DBIsvydesign <-
  function(formula , design , md , ...) {
    md <- formula_dimensions(formula , if (missing(md)) NULL else md)
    design <- do.call(load_variables , c(list(design , stats::formula(md)) , threshold_formulas(md)))
    if (inherits(design , "svyrep.design"))
      svyafc.svyrep.design(md , design , ...)
    else
      svyafc.survey.design(md , design , ...)
  }


### arguments -------------------------------------------------------------------

# the object with the dimensions, which can be in the place of the formula. with md, the formula is optional
formula_dimensions <- function(formula , md) {
  if (missing(formula)) formula <- NULL
  if (inherits(formula , "multidimensional")) {
    if (!is.null(md)) stop("the dimensions are both in formula= and in md=. use only one of them." , call. = FALSE)
    return(formula)
  }
  if (is.null(md))
    stop("the thresholds are missing. create an object with multidimensional(), and use it in md=, or in the place of the formula." , call. = FALSE)
  if (!inherits(md , "multidimensional"))
    stop("md= must be an object created by multidimensional()." , call. = FALSE)
  if (!is.null(formula) && (!inherits(formula , "formula") || !setequal(all.vars(formula) , names(md))))
    stop("formula= must have the same variables as md=. use formula( md )." , call. = FALSE)
  md
}

# the cutoffs: the ones of the call, the one of the object or, if none was given, 0
afc_cutoffs <- function(k , md) {
  w <- attr(md , "weights")
  k <- check_k(k , w)
  if (anyNA(k)) k <- attr(md , "k")
  if (is.na(k[1])) {
    warning(
      "`k` was not set, so anyone deprived in at least one of the " , length(md) ,
      " dimensions counts as poor. to choose another value, see summary( md , design ), and set `k` in multidimensional() or svyafc(). use k = 0 to keep this rule without the warning." ,
      call. = FALSE
    )
    k <- 0
  }
  tolerance <- count_tolerance(sum(w))
  small <- k > tolerance & k < min(w) - tolerance
  if (any(small))
    message(
      "k = " , paste(number(k[small]) , collapse = ", ") , " is smaller than all the weights, so it is the same as any deprivation. `k` is in the unit of the weights, which add up to " ,
      number(sum(w)) , "."
    )
  k
}

check_count_fun <- function(count_fun , g) {
  if (!is_number(g) || g < 0) stop("g= must be a number greater or equal to 0." , call. = FALSE)
  if (is.null(count_fun)) return(invisible(TRUE))
  if (!is.function(count_fun)) stop("count_fun= must be a function." , call. = FALSE)
  if (g != 0) stop("count_fun= replaces g=. use only one of them." , call. = FALSE)
  if (!isTRUE(all.equal(as.numeric(count_fun(0)) , 0)))
    stop("count_fun= must give 0 for a count of 0, which means no deprivation." , call. = FALSE)
  invisible(TRUE)
}


### who is poor -----------------------------------------------------------------

# check everything and compute, for each row of the domain, the values whose means give the
# estimates. returns a list with
#   data      the output of check_multidimensional
#   relative  the relative thresholds, with their linearized variables
#   w , wf    the weights of the domain, without the rows that are left out, and of the full
#             sample
#   rows      the rows with w different from zero
#   parts     the count and the score of each of these rows (see afc_parts)
#   values    matrix with three columns for each k (see afc_values)
#   missing   counts of missing values
# `exclude` has the rows that are left out for another reason, such as a missing subgroup.
afc_setup <- function(md , design , k , g = 0 , na.rm = NA , count_fun = NULL , bandwidth = "N" , quiet = FALSE , exclude = NULL) {
  check_count_fun(count_fun , g)
  if (!inherits(md , "multidimensional")) stop("md= must be an object created by multidimensional()." , call. = FALSE)
  na.rm <- if (length(na.rm) == 1 && is.na(na.rm)) attr(md , "na.rm") else check_na(na.rm)
  k <- if (quiet) k else afc_cutoffs(k , md)

  data <- check_multidimensional(md , design , gaps = g > 0)
  if (!quiet) {
    not.strict <- names(md)[vapply(data$specs , function(s) isFALSE(s$strict) , NA)]
    warn_experimental(
      bandwidth = bandwidth ,
      others = c(
        if (any(is_relative(md))) "relative thresholds" ,
        if (length(not.strict) > 0) "strict = FALSE" ,
        if (!is.null(count_fun) && any(k > 0)) "count_fun with k > 0"
      )
    )
  }

  # missing values, in the domain
  domain <- which(data$w != 0)
  incomplete <- rowSums(data$missing) > 0
  missing <-
    list(
      people = sum(incomplete[domain]) ,
      share = sum(data$w[domain][incomplete[domain]]) / sum(data$w) ,
      left.out = if (na.rm == "omit") sum(incomplete[domain]) else 0 ,
      dimensions = colSums(data$missing[domain , , drop = FALSE])
    )

  # relative thresholds, from everyone with a known value in the full sample
  relative <- relative_thresholds(data , design , bandwidth , keep = na.rm == "keep")

  w <- data$w
  if (na.rm == "omit") w[incomplete] <- 0
  if (!is.null(exclude)) w[exclude] <- 0
  rows <- which(w != 0)

  # who is deprived. the warning looks at the full sample
  full <- which(data$wf != 0)
  dep <- deprivation_matrix(data , relative , full)
  if (!quiet) warn_extremes(dep)
  dep <- dep[match(rows , full) , , drop = FALSE]

  weights <- attr(md , "weights")
  afc <-
    list(
      md = md ,
      data = data ,
      relative = relative ,
      w = w ,
      wf = data$wf ,
      rows = rows ,
      k = k ,
      g = g ,
      count_fun = count_fun ,
      na.rm = na.rm ,
      omega = weights / sum(weights) ,
      whole = whole_weights(weights) ,
      total = sum(weights) ,
      missing = missing ,
      labels = afc_labels(k , g , count_fun)
    )
  # a missing value that is kept makes all the estimates missing
  afc$unknown <- na.rm == "keep" && (missing$people > 0 || any(vapply(relative , function(r) is.na(r$value) , NA)))
  # without this, a missing dimension counts as no deprivation
  dep[is.na(dep)] <- FALSE

  afc$dep <- dep
  afc$gaps <- if (g > 0) afc_gaps(afc , dep)
  afc$parts <- afc_parts(afc , dep , afc$gaps)
  afc$values <- afc_values(afc , afc$parts$count , afc$parts$score)
  if (afc$unknown) afc$values[] <- NA_real_
  afc
}

afc_labels <- function(k , g , count_fun) {
  index <- if (!is.null(count_fun)) "index" else paste0("M" , number(g))
  labels <- c("H" , "A" , index)
  if (length(k) == 1) return(labels)
  # as many digits as needed to tell them apart
  digits <- 4
  while (anyDuplicated(number(unique(k) , digits)) && digits < 15) digits <- digits + 1
  as.vector(outer(labels , number(k , digits) , paste , sep = "_"))
}

# thresholds of a numeric dimension for the rows of the domain
afc_threshold <- function(afc , v) {
  if (!is.null(afc$relative[[v]])) return(afc$relative[[v]]$value)
  rows_of(afc$data$thresh[[v]] , afc$rows)
}

# normalized gaps, to the power g, of one dimension
afc_gap <- function(y , thresh , dep , g) {
  gap <- (thresh - y) / thresh
  ifelse(dep , if (g == 1) gap else gap ^ g , 0)
}

afc_gaps <- function(afc , dep) {
  gaps <- vapply(colnames(dep) , function(v)
    afc_gap(afc$data$x[[v]][afc$rows] , afc_threshold(afc , v) , dep[, v] , afc$g) , numeric(nrow(dep)))
  matrix(gaps , nrow(dep) , ncol(dep) , dimnames = dimnames(dep))
}

# the weights as whole numbers, if they are multiples of 1, 1 / 2, ... or 1 / 1000. their sums
# are then exact, and the shares are the numbers closest to the right ones
whole_weights <- function(weights) {
  for (m in 1:1000) {
    whole <- round(weights * m)
    if (all(whole > 0 & abs(weights * m - whole) <= 1e-12 * whole)) return(whole)
  }
  weights
}

# count of each person, as a share of the total weight. a function of the count can have a step,
# such as the one at 1 / 3, so the shares cannot have the rounding errors of a sum of shares.
# with weights that are not multiples as above, only the largest count is corrected.
afc_count <- function(afc , dep) {
  count <- drop(dep %*% afc$whole) / sum(afc$whole)
  count[abs(count - 1) <= count_tolerance(1)] <- 1
  count
}

# count of each person, and the score whose mean among
# everyone, with zeros for people who are not poor, is the index
afc_parts <- function(afc , dep , gaps) {
  count <- afc_count(afc , dep)
  list(count = count , score = if (afc$g > 0) drop(gaps %*% afc$omega) else afc_score(afc , count))
}

# score with g = 0: the count, or a function of it
afc_score <- function(afc , count) {
  if (is.null(afc$count_fun) || length(count) == 0) return(count)
  # sums of weights can be slightly above 1
  score <- afc$count_fun(pmin(pmax(count , 0) , 1))
  if (!is.numeric(score) || length(score) != length(count) || !all(is.finite(score)))
    stop("count_fun= must return one finite number for each count between 0 and 1." , call. = FALSE)
  score
}

# for each k: is the person poor, the count of the poor, and the score of the poor
afc_values <- function(afc , count , score) {
  tolerance <- count_tolerance(1)
  values <- lapply(afc$k , function(k) {
    # with any k, only people with some deprivation can be poor
    poor <- count > tolerance & count >= k / afc$total - tolerance
    cbind(1 * poor , count * poor , score * poor)
  })
  do.call(cbind , values)
}


### estimates -------------------------------------------------------------------

afc_means <- function(values , w) {
  N <- sum(w)
  if (N == 0) return(rep(NA_real_ , ncol(values)))
  drop(crossprod(values , w)) / N
}

# positions of the intensity: the second of each three
afc_intensity <- function(n) seq(2 , n , 3)

# from the means to the estimates: the intensity is the ratio of two means. it is NaN if
# nobody is poor
afc_estimates <- function(means) {
  A <- afc_intensity(length(means))
  means[A] <- means[A] / means[A - 1]
  means
}

# the final estimates, with a warning if nobody is poor
afc_check_estimates <- function(estimate , afc) {
  A <- afc_intensity(length(estimate))
  nobody <- !is.na(estimate[A - 1]) & estimate[A - 1] == 0
  if (any(nobody))
    warning(
      "nobody is poor in this domain with `k` = " , paste(number(afc$k[nobody]) , collapse = ", ") ,
      ", so A does not exist and is NA." ,
      call. = FALSE
    )
  estimate[is.nan(estimate)] <- NA
  names(estimate) <- afc$labels
  estimate
}

# linearized variables of the estimates, with one row for each row of the design
afc_linearized <- function(afc , means , bandwidth = "N") {
  lin <- matrix(0 , length(afc$w) , length(means))
  if (afc$unknown || length(afc$rows) == 0) {
    lin[] <- NA_real_
    return(lin)
  }
  w <- afc$w[afc$rows]
  N <- sum(w)
  lin[afc$rows , ] <- sweep(afc$values , 2 , means) / N

  # each relative threshold changes who is deprived, who is poor and the gaps
  for (v in names(afc$relative)) {
    th <- afc$relative[[v]]
    lin <- lin + outer(th$lin , afc_slope(afc , v , th$value , w , bandwidth))
  }

  # ratio of the mean count of the poor and the poverty rate
  A <- afc_intensity(length(means))
  for (a in A) lin[, a] <- (lin[, a] - means[a] / means[a - 1] * lin[, a - 1]) / means[a - 1]
  lin[afc$wf == 0 , ] <- 0
  lin
}

# part of each person in the density of y at the threshold (see kernel_density)
afc_kernel <- function(y , w , N , thresh , bandwidth) {
  h <- if (is.numeric(bandwidth)) bandwidth else h_fun(y , w , bandwidth)
  w * exp(-(((thresh - y) / h) ^ 2) / 2) / sqrt(2 * pi) / (N * h)
}

# derivative of the normalized gaps, to the power g, with respect to the threshold
afc_gap_slope <- function(y , thresh , dep , g) {
  if (g == 1) return(ifelse(dep , y / thresh ^ 2 , 0))
  ifelse(dep & y < thresh , g * ((thresh - y) / thresh) ^ (g - 1) * y / thresh ^ 2 , 0)
}

# derivative of the means with respect to the threshold of dimension v
afc_slope <- function(afc , v , thresh , w , bandwidth) {
  N <- sum(w)
  omega <- afc$omega[[v]]
  known <- !afc$data$missing[afc$rows , v]
  y <- afc$data$x[[v]][afc$rows][known]
  wk <- w[known]
  dep <- afc$dep[known , v]

  # without and with the deprivation in v, the other dimensions as they are. at the
  # threshold, the gap is zero, so the score only changes with g = 0
  without <- with <- afc$dep[known , , drop = FALSE]
  without[, v] <- FALSE
  with[, v] <- TRUE
  count0 <- afc_count(afc , without)
  count1 <- afc_count(afc , with)
  if (afc$g > 0) {
    score0 <- score1 <- afc$parts$score[known] - omega * afc$gaps[known , v]
  } else {
    score0 <- afc_score(afc , count0)
    score1 <- afc_score(afc , count1)
  }
  jump <- afc_values(afc , count1 , score1) - afc_values(afc , count0 , score0)

  slope <- drop(crossprod(jump , afc_kernel(y , wk , N , thresh , bandwidth)))

  # the gaps of the poor grow with the threshold
  if (afc$g > 0) {
    dgap <- afc_gap_slope(y , thresh , dep , afc$g)
    index <- afc_intensity(length(slope)) + 1
    poor <- afc$values[known , index - 2 , drop = FALSE]
    slope[index] <- slope[index] + drop(crossprod(poor , omega * dgap * wk)) / N
  }
  slope
}

# functions that give each relative threshold from a set of weights of the full sample, whose
# rows are `rows`
afc_threshold_functions <- function(afc , rows) {
  relative <- names(afc$relative)
  lapply(stats::setNames(relative , relative) , function(v) {
    spec <- afc$data$specs[[v]]
    y <- afc$data$x[[v]][rows]
    known <- which(!is.na(y))
    y <- y[known]
    if (spec$type_thresh == "relm") return(function(wi) relative_line(spec$percent , center_mean(y , wi[known])))
    qfun <- quantile_function(y)
    function(wi) relative_line(spec$percent , qfun(wi[known] , spec$quantiles))
  })
}

# estimates of each replicate, with one row for each. where nobody is poor, the intensity is
# the one of the sample, because survey discards replicates with missing values
afc_replicates <- function(afc , design , estimate) {
  relative <- names(afc$relative)

  # the estimates are missing, but missing replicates would stop svyby(), also for the other
  # domains
  if (afc$unknown) {
    means <- matrix(0 , ncol(design$repweights) , length(estimate))
  } else if (length(relative) == 0) {
    means <- replicate_estimates(design , afc$w , afc$rows , function(wi) afc_means(afc$values , wi))
  } else {
    # the part of the dimensions with absolute thresholds does not change
    fixed <- setdiff(names(afc$md) , relative)
    score.fixed <- if (afc$g > 0) drop(afc$gaps[, fixed , drop = FALSE] %*% afc$omega[fixed])

    rows <- which(afc$wf != 0)
    domain <- match(afc$rows , rows)
    thresholds <- afc_threshold_functions(afc , rows)
    x <- lapply(stats::setNames(relative , relative) , function(v) afc$data$x[[v]][afc$rows])

    means <- replicate_estimates(design , afc$wf , rows , function(wi) {
      deprived <- afc$dep
      score <- score.fixed
      for (v in relative) {
        th <- thresholds[[v]](wi)
        dep <- is_poor(x[[v]] , th , afc$data$specs[[v]]$strict)
        dep[is.na(dep)] <- FALSE
        deprived[, v] <- dep
        if (afc$g > 0) score <- score + afc$omega[[v]] * afc_gap(x[[v]] , th , dep , afc$g)
      }
      count <- afc_count(afc , deprived)
      if (afc$g == 0) score <- afc_score(afc , count)
      afc_means(afc_values(afc , count , score) , wi[domain])
    })
  }

  A <- afc_intensity(ncol(means))
  nobody <- integer(length(A))
  for (i in seq_along(A)) {
    a <- A[i]
    zero <- !is.na(means[, a - 1]) & means[, a - 1] == 0
    means[, a] <- means[, a] / means[, a - 1]
    # if nobody is poor in the sample either, the intensity and its variance are missing
    means[zero , a] <- if (is.na(estimate[a])) 0 else estimate[a]
    if (!is.na(estimate[a])) nobody[i] <- sum(zero)
  }
  if (any(nobody > 0))
    message(
      "nobody is poor in some replicates, which use the estimate of A in the sample: " ,
      paste0(nobody[nobody > 0] , " of " , nrow(means) , " with k = " , number(afc$k[nobody > 0]) , collapse = ", ") , "."
    )
  colnames(means) <- afc$labels
  means
}


### result ------------------------------------------------------------------------

afc_result <- function(estimate , variance , afc , type) {
  rval <- estimate
  attr(rval , "var") <- variance
  attr(rval , "statistic") <- "alkire-foster"
  dimensions <- as.data.frame(afc$md)
  dimensions$threshold <- afc_threshold_values(afc)
  attr(rval , "dimensions") <- dimensions
  attr(rval , "parameters") <-
    list(k = afc$k , g = afc$g , na.rm = afc$na.rm , count_fun = afc$count_fun , weights = attr(afc$md , "weights"))
  attr(rval , "extra") <- afc$missing
  class(rval) <- c("cvyafc" , "cvystat" , type)
  rval
}

# thresholds with only one value. the others are missing
afc_threshold_values <- function(afc)
  unname(vapply(names(afc$md) , function(v) {
    th <- if (!is.null(afc$relative[[v]])) afc$relative[[v]]$value else afc$data$thresh[[v]]
    if (length(th) == 1) as.numeric(th) else NA_real_
  } , 0))

#' @export
print.cvyafc <- function(x , digits = 4 , ...) {
  whole <- x
  if (is.list(x)) x <- x[[1]]
  p <- attr(x , "parameters")
  est <- coef(x)
  se <- sqrt(diag(as.matrix(attr(x , "var"))))

  if (length(p$k) == 1) {
    cat("Alkire-Foster measures, poor: " , poor_rule(p$k , p$weights) , "\n\n" , sep = "")
    m <- cbind(coef = est , SE = se)
    if (!is.null(attr(whole , "deff"))) m <- cbind(m , DEff = diag(as.matrix(attr(whole , "deff"))))
  } else {
    cat("Alkire-Foster measures, by poverty cutoff, of a total weight of " , number(sum(p$weights)) , "\n\n" , sep = "")
    labels <- sub("_[^_]*$" , "" , names(est)[1:3])
    m <- do.call(cbind , lapply(1:3 , function(i) cbind(est[seq(i , length(est) , 3)] , se[seq(i , length(se) , 3)])))
    dimnames(m) <- list(paste("k =" , number(p$k)) , as.vector(rbind(labels , "SE")))
  }
  print(m , digits = digits)

  print_afc_notes(x)
  invisible(whole)
}

# the estimated thresholds and the missing values, below the estimates
print_afc_notes <- function(x) {
  p <- attr(x , "parameters")
  dims <- attr(x , "dimensions")
  relative <- which(dims$type == "relative")
  if (length(relative) > 0)
    cat("\nestimated thresholds: " , paste0(dims$dimension[relative] , " " , number(dims$threshold[relative] , 7) , collapse = ", ") , "\n" , sep = "")
  if (p$na.rm != "keep") cat("\n" , missing_text(attr(x , "extra")) , "\n" , sep = "")
}

missing_text <- function(missing) {
  if (missing$people == 0) return("missing values: none")
  most <- which.max(missing$dimensions)
  paste0(
    "missing values: " , missing$people , " people with a missing dimension (" , share(missing$share , 1) , " of the population), " ,
    if (missing$left.out > 0) "left out" else "taken as not deprived in it" ,
    ". most in " , quoted(names(missing$dimensions)[most]) , ": " , missing$dimensions[[most]]
  )
}
