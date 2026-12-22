#' Relative median income ratio
#'
#' Estimate the ratio between the median income of people with age above 65 and the median income of people with age below 65.
#'
#'
#' @param formula a formula specifying the income variable
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param age formula defining the variable age
#' @param agelim the age cutpoint, the default is 65
#' @param quantiles income quantile, usually .5 (median)
#' @param na.rm Should cases with missing values be dropped?
#' @param med_old return the median income of people older than agelim
#' @param med_young return the median income of people younger than agelim
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation is outside the domain.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.replicates Return the replicate estimates?
#' @param ... arguments passed on to `survey::oldsvyquantile`
#'
#' @details you must run the \code{\link{convey_prep}} function on your survey design object immediately after creating it with the \code{svydesign} or \code{svrepdesign} function or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration.
#'
#' @return Object of class "\code{cvystat}", which are vectors with a "\code{var}" attribute giving the variance and a "\code{statistic}" attribute giving the name of the statistic.
#'
#' @author Djalma Pessoa and Anthony Damico
#' @seealso \code{\link{svyarpt}}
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
#' # missing completely at random, missingness rate = .20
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
    check_one_variable(formula)
    UseMethod("svyrmir", design)
  }

#' @rdname svyrmir
#' @export
svyrmir.survey.design <-
  function(formula,
           design,
           age,
           agelim = 65,
           quantiles = 0.5,
           na.rm = FALSE,
           med_old = FALSE,
           med_young = FALSE,
           linearized = FALSE,
           influence = FALSE,
           ...) {
    # check the design
    check_design(design)

    # collect income data and ages
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]
    agevar <- model.frame(age , design$variables , na.action = na.pass)[[1]]

    # collect weights of the domain
    w <- as.vector(weights(design , "sampling"))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) w[is.na(incvar) | is.na(agevar)] <- 0
    incvar[w == 0] <- 0

    # bandwidth of the whole domain
    h <- h_fun(incvar , w)

    # median of each age group, and its linearized variable
    group_quantile <- function(group , label) {
      wg <- ifelse(!is.na(group) & group , w , 0)
      if (all(wg == 0))
        stop(paste("zero records in the set of" , label , "people"))
      q <- domain_quantile(incvar , wg , design , quantiles , ...)
      list(value = q ,
           lin = quantile_linearized(incvar , wg , quantiles , q , kernel_density(incvar , wg , q , h)))
    }
    MED1 <- group_quantile(agevar < agelim , "non-elderly")
    MED2 <- group_quantile(agevar >= agelim , "elderly")

    # linearize ratio of medians
    RMED <- contrastinf(quote(MED2 / MED1) , list(MED1 = MED1 , MED2 = MED2))

    # point estimate
    estimate <- RMED$value

    # name of the estimate
    labels <- income_name(formula)

    # linearized variable
    lin <- as.matrix(RMED$lin)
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

    # build result object
    rval <- as.vector(estimate)
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "rmir"
    if (med_old) attr(rval , "med_old") <- MED2$value
    if (med_young) attr(rval , "med_young") <- MED1$value
    class(rval) <- c("cvystat" , "svystat")
    attr(rval , "lin") <- drop(lin)
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * w
    if (linearized || influence)
      attr(rval , "index") <-
        if (is.null(design$full_weights)) as.numeric(rownames(design$variables))
        else as.numeric(seq_along(w))

    rval
  }

#' @rdname svyrmir
#' @export
svyrmir.svyrep.design <-
  function(formula,
           design,
           age,
           agelim = 65,
           quantiles = 0.5,
           na.rm = FALSE,
           med_old = FALSE,
           med_young = FALSE,
           return.replicates = FALSE,
           ...) {
    # check the design
    check_design(design)

    # collect income data and ages
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]
    agevar <- model.frame(age , design$variables , na.action = na.pass)[[1]]

    # collect weights of the domain
    w <- as.vector(weights(design , "sampling"))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) w[is.na(incvar) | is.na(agevar)] <- 0
    incvar[w == 0] <- 0

    # rows used by the replicates
    rows <- which(w != 0)
    y <- incvar[rows]
    agevar <- agevar[rows]

    # medians of the old and of the young, and their ratio
    old <- which(agevar >= agelim)
    young <- which(agevar < agelim)
    qfun.old <- quantile_function(y[old])
    qfun.young <- quantile_function(y[young])
    ComputeRmir <- function(w) {
      # the age groups are not known if an age is missing
      if (anyNA(agevar)) return(rep(NA_real_ , 3))
      above <- qfun.old(w[old] , quantiles)
      below <- qfun.young(w[young] , quantiles)
      c(above , below , above / below)
    }

    # compute point estimate and replicates
    est <- ComputeRmir(w[rows])
    qq <-
      replicate_estimates(design , w , rows , function(wi) ComputeRmir(wi)[3])

    # point estimate and replicates
    estimate <- est[3]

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

    # build result object
    rval <- as.vector(estimate)
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "rmir"
    attr(rval , "lin") <- NA
    if (med_old) attr(rval , "med_old") <- est[1]
    if (med_young) attr(rval , "med_young") <- est[2]
    class(rval) <- c("cvystat" , "svrepstat")

    # keep replicates
    if (return.replicates) {
      if (is.matrix(qq)) colnames(qq) <- labels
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
