#' Relative median income ratio
#'
#' Estimate the ratio between the median income of the people aged 65 or older and the median income of the people younger than 65, or of another age given in \code{agelim}.
#'
#'
#' @param formula a formula specifying the income variable, or several, such as \code{~ y1 + y2} (see the section \emph{Several variables})
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param age formula defining the variable age
#' @param agelim the age cutpoint, the default is 65
#' @param quantiles income quantile, usually .5 (median)
#' @param na.rm Should cases with missing values be dropped, in the income or in the age? If \code{FALSE}, the result is \code{NA} if one of them is missing in the domain.
#' @param med_old return the median income of people with age \code{agelim} or older
#' @param med_young return the median income of people younger than \code{agelim}
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation is outside the domain.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.if Which form of the linearized variable should be returned? \code{"none"}, \code{"linearized"}, \code{"influence"}, \code{"hampel"} (the influence function) or \code{"rif"} (the recentered influence function). See the section \emph{Linearized variables and influence functions}.
#' @param bandwidth bandwidth of the estimated densities: \code{"N"} (the default), \code{"n"} or \code{"robust"}, which are the rules of \code{\link{h_fun}}, or a positive number, in the unit of the incomes. The rule \code{"robust"} is meant for incomes with a heavy upper tail. Only the default was matched with published results; the other options are experimental, and give a warning. It changes the standard errors of linearized designs, not the estimates.
#' @param return.replicates Return the replicate estimates?
#' @param ... in linearized designs, arguments of \code{\link[survey]{oldsvyquantile}}, of which only \code{f} can change the results, and only if \code{formula} is given by its name, as in \code{formula = ~ y}. Without it, R takes \code{f} as \code{formula}. The quantiles always use \code{method = "constant"}: another \code{method} is ignored. Replicate-weighted designs ignore all these arguments
#'
#' @details this measure uses only the rows of the domain, so it works on any design. The \code{\link{convey_prep}} function is needed only for the covariances between domains (see \code{\link{svyby.convey.design}}). If you use it, run it immediately after creating the design with \code{svydesign} or \code{svrepdesign} or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration.
#'
#' The ratio has no clear meaning if one of the two medians is zero or negative, as it can be with negative incomes, and there is no warning.
#'
#' @section Formulas:
#' Let \eqn{\hat{m}_1} be the quantile of order \code{quantiles} of the incomes of the people younger than \code{agelim}, \eqn{\hat{m}_2} the one of the people of this age or older, and \eqn{z_k^{1}} and \eqn{z_k^{2}} their linearized variables, given in \code{\link{svyiqalpha}} and equal to zero outside the group. The two densities use the bandwidth of the whole domain. The estimator is
#' \deqn{\hat{R} = \frac{\hat{m}_2}{\hat{m}_1}}
#' and its linearized variable is
#' \deqn{z_k = \frac{z_k^{2} - \hat{R} z_k^{1}}{\hat{m}_1}}
#'
#' @inheritSection linearized_variables Linearized variables and influence functions
#' @inheritSection linearized_variables Several variables
#' @inheritSection linearized_variables Incomes with many equal values
#'
#' @return Object of class \code{cvystat}, and also \code{svystat} or, in replicate-weighted designs, \code{svrepstat}: the estimates, with the attributes \code{var}, their variance or, if there are several, their covariance matrix, and \code{statistic}, the name of the measure. The functions \code{coef}, \code{SE}, \code{vcov} and \code{confint} work on it. With \code{return.replicates = TRUE}, the result of a replicate-weighted design is a list with this object, \code{mean}, and the estimates of the replicates, \code{replicates}.
#'
#' @author Djalma Pessoa and Anthony Damico
#' @seealso \code{\link{svyarpt}}
#'
#' @references Guillaume Osier (2009). Variance estimation for complex indicators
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
#' library(survey)
#' library(laeken)
#' data(eusilc) ; names( eusilc ) <- tolower( names( eusilc ) )
#'
#' # missing completely at random, missingness rate = .20
#' set.seed( 1 )
#' ind_miss <- rbinom(nrow(eusilc), 1, .20 )
#' eusilc$eqincome_miss <- eusilc$eqincome
#' is.na(eusilc$eqincome_miss)<- ind_miss==1
#'
#' # linearized design
#' des_eusilc <- svydesign( ids = ~rb030 , strata = ~db040 ,  weights = ~rb050 , data = eusilc )
#' des_eusilc <- convey_prep(des_eusilc)
#'
#' svyrmir( ~eqincome , design = des_eusilc , age = ~age, med_old = TRUE )
#'
#' # replicate-weighted design
#' des_eusilc_rep <- as.svrepdesign( des_eusilc , type = "bootstrap" )
#' des_eusilc_rep <- convey_prep(des_eusilc_rep)
#'
#' svyrmir( ~eqincome , design = des_eusilc_rep, age= ~age, med_old = TRUE )
#'
#' \dontrun{
#'
#' # linearized design using a variable with missings
#' svyrmir( ~ eqincome_miss , design = des_eusilc,age= ~age)
#' svyrmir( ~ eqincome_miss , design = des_eusilc , age= ~age, na.rm = TRUE )
#' # replicate-weighted design using a variable with missings
#' svyrmir( ~ eqincome_miss , design = des_eusilc_rep,age= ~age )
#' svyrmir( ~ eqincome_miss , design = des_eusilc_rep ,age= ~age, na.rm = TRUE )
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
#' svyrmir( ~eqincome , design = dbd_eusilc , age = ~age )
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @export
svyrmir <-
  function(formula, design, ...) {
    check_variables(formula)
    UseMethod("svyrmir", design)
  }

#' @rdname svyrmir
#' @export
svyrmir.survey.design <-
  function(formula ,
           design ,
           age ,
           agelim = 65 ,
           quantiles = 0.5 ,
           na.rm = FALSE ,
           med_old = FALSE ,
           med_young = FALSE ,
           linearized = FALSE ,
           influence = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           bandwidth = "N" ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_bandwidth(bandwidth)
    check_order(quantiles , "quantiles")
    check_one_number(agelim , "agelim")
    check_one_variable(age , "age")
    check_design(design)
    warn_experimental(bandwidth = bandwidth)

    # collect income data and ages, with one column for each variable
    incvar <- income_data(formula , design)
    agevar <- income_data(age , design , "age")[, 1]

    # name of each estimate
    labels <- income_names(formula)

    # collect weights of the domain, with one column for each variable
    w <- matrix(weights(design , "sampling") , nrow(incvar) , length(labels))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) w[is.na(incvar) | is.na(agevar)] <- 0
    incvar[w == 0] <- 0

    # point estimates and linearized variables
    estimate <- rep(NA_real_ , length(labels))
    lin <- matrix(0 , nrow(incvar) , length(labels) , dimnames = list(rownames(design$variables) , labels))
    # medians of the old and of the young, one row for each variable
    medians <- matrix(NA_real_ , length(labels) , 2)
    for (v in seq_along(labels)) {
      rmir <-
        rmir_linearized(incvar[, v] , w[, v] , agevar , agelim , quantiles , design , bandwidth , ...)
      estimate[v] <- rmir$value
      medians[v , ] <- rmir$medians
      lin[, v] <- rmir$lin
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
    attr(rval , "statistic") <- "rmir"
    if (med_old) attr(rval , "med_old") <- name_values(medians[, 1] , labels)
    if (med_young) attr(rval , "med_young") <- name_values(medians[, 2] , labels)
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

#' @rdname svyrmir
#' @export
svyrmir.svyrep.design <-
  function(formula ,
           design ,
           age ,
           agelim = 65 ,
           quantiles = 0.5 ,
           na.rm = FALSE ,
           med_old = FALSE ,
           med_young = FALSE ,
           linearized = FALSE ,
           return.replicates = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           bandwidth = "N" ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_bandwidth(bandwidth)
    check_order(quantiles , "quantiles")
    check_one_number(agelim , "agelim")
    check_one_variable(age , "age")
    check_design(design)
    warn_experimental(bandwidth = bandwidth)

    # collect income data and ages, with one column for each variable
    incvar <- income_data(formula , design)
    agevar <- income_data(age , design , "age")[, 1]

    # name of each estimate
    labels <- income_names(formula)

    # collect weights of the domain, with one column for each variable
    w <- matrix(weights(design , "sampling") , nrow(incvar) , length(labels))

    # treat missing values: rows with a weight of zero do not count
    missings <- na.rm & (is.na(incvar) | is.na(agevar))
    w[missings] <- 0

    # rows used by the estimate or by a replicate
    used <- replicate_rows(design , w , missings)

    # point estimates and replicates
    estimate <- rep(NA_real_ , length(labels))
    qq <- list()
    # medians of the old and of the young, one row for each variable
    medians <- matrix(NA_real_ , length(labels) , 2)
    for (v in seq_along(labels)) {
      rows <- which(used[, v])
      y <- incvar[rows , v]

      # medians of the old and of the young, and their ratio
      ages <- agevar[rows]
      old <- which(ages >= agelim)
      young <- which(ages < agelim)
      domain <- w[rows , v] != 0
      if (!anyNA(ages[domain])) {
        if (!any(domain[young])) stop_no_ages("non-elderly")
        if (!any(domain[old])) stop_no_ages("elderly")
      }
      qfun.old <- quantile_function(y[old])
      qfun.young <- quantile_function(y[young])
      ComputeRmir <- function(w) {
        # the age groups are not known if an age is missing
        if (anyNA(ages[w != 0])) return(rep(NA_real_ , 3))
        above <- qfun.old(w[old] , quantiles)
        below <- qfun.young(w[young] , quantiles)
        c(above , below , above / below)
      }

      est <- ComputeRmir(w[rows , v])
      estimate[v] <- est[3]
      medians[v , ] <- est[1:2]
      qq[[v]] <-
        replicate_estimates(design , w[, v] , rows , function(wi) ComputeRmir(wi)[3])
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
    if (linearized || return.if != "none") {
      lin <- matrix(0 , nrow(incvar) , length(labels) , dimnames = list(rownames(design$variables) , labels))
      for (v in seq_along(labels))
        lin[, v] <-
          rmir_linearized(incvar[, v] , w[, v] , agevar , agelim , quantiles , design , bandwidth)$lin
      lin[w == 0] <- 0
    }

    # build result object
    rval <- estimate
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "rmir"
    attr(rval , "lin") <- NA
    if (med_old) attr(rval , "med_old") <- name_values(medians[, 1] , labels)
    if (med_young) attr(rval , "med_young") <- name_values(medians[, 2] , labels)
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

#' @rdname svyrmir
#' @export
svyrmir.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svyrmir", design)
  }

# one of the age groups is empty, in all the kinds of design
stop_no_ages <- function(label)
  stop("zero records in the set of " , label , " people" , call. = FALSE)

# ratio of the medians of the old and of the young, and its linearized variable
rmir_linearized <-
  function(y , w , age , agelim , quantiles , design , bandwidth = "N" , ...) {
    # the age groups are not known if an age is missing
    if (anyNA(age[w != 0]))
      return(list(value = NA_real_ , lin = rep(NA_real_ , length(y)) , medians = rep(NA_real_ , 2)))

    # both densities use the bandwidth of the whole domain
    if (!is.numeric(bandwidth)) bandwidth <- h_fun(y , w , bandwidth)

    # median of each age group, and its linearized variable
    group_quantile <- function(group , label) {
      wg <- ifelse(!is.na(group) & group , w , 0)
      if (all(wg == 0)) stop_no_ages(label)
      q <- domain_quantile(y , wg , design , quantiles , ...)
      list(value = q , lin = quantile_linearized(y , wg , quantiles , q , bandwidth))
    }
    MED1 <- group_quantile(age < agelim , "non-elderly")
    MED2 <- group_quantile(age >= agelim , "elderly")

    # linearize ratio of medians
    RMED <- contrastinf(quote(MED2 / MED1) , list(MED1 = MED1 , MED2 = MED2))
    list(value = RMED$value , lin = RMED$lin , medians = c(MED2$value , MED1$value))
  }
