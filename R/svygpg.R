#' Linearization of the gender pay (wage) gap
#'
#' Estimate the difference between the average gross hourly earnings of men and women expressed as a percentage of the average gross hourly earnings of men.
#'
#'
#' @param formula a formula specifying the gross hourly earnings variable
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param sex formula with a factor or character variable with the labels 'male' and 'female', in any order
#' @param na.rm Should cases with missing values be dropped?
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation is outside the domain.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.replicates Return the replicate estimates?
#' @param ... future expansion
#'
#' @details you must run the \code{\link{convey_prep}} function on your survey design object immediately after creating it with the \code{svydesign} or \code{svrepdesign} function or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration.
#'
#'@return Object of class "\code{cvystat}", which are vectors with a "\code{var}" attribute giving the variance and a "\code{statistic}" attribute giving the name of the statistic.
#'
#' @author Djalma Pessoa and Anthony Damico
#'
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
#' library(laeken)
#' library(survey)
#' data(ses)
#' names( ses ) <- gsub( "size" , "size_" , tolower( names( ses ) ) )
#' des_ses <- svydesign(id=~1, weights=~weights, data=ses)
#' des_ses <- convey_prep(des_ses)
#'
#' # linearized design
#' svygpg(~earningshour, des_ses, ~sex)
#' # replicate-weighted design
#' des_ses_rep <-  as.svrepdesign( des_ses , type = "bootstrap" )
#' des_ses_rep <- convey_prep(des_ses_rep)
#'
#' svygpg(~earningshour, des_ses_rep, ~sex)
#'
#' \dontrun{
#'
#' # database-backed design
#' library(RSQLite)
#' library(DBI)
#' dbfile <- tempfile()
#' conn <- dbConnect( RSQLite::SQLite() , dbfile )
#' dbWriteTable( conn , 'ses' , ses )
#'
#' dbd_ses <- svydesign(id=~1, weights=~weights, data="ses", dbname=dbfile, dbtype="SQLite")
#' dbd_ses <- convey_prep( dbd_ses )
#'
#' svygpg(formula=~earningshour, design=dbd_ses, sex= ~sex)
#'
#' dbRemoveTable( conn , 'ses' )
#'
#' }
#'
#' @export
svygpg <-
  function(formula, design, ...) {
    check_one_variable(formula)
    UseMethod("svygpg", design)
  }

#' @rdname svygpg
#' @export
svygpg.survey.design <-
  function(formula, design, sex,  na.rm = FALSE,
           linearized = FALSE, influence = FALSE, ...) {
    # check the design
    check_design(design)

    # collect wage data and sex
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]
    sexvar <- model.frame(sex , design$variables , na.action = na.pass)[[1]]

    # collect weights of the domain
    w <- as.vector(weights(design , "sampling"))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) w[is.na(incvar) | is.na(sexvar)] <- 0
    incvar[w == 0] <- 0

    # one indicator for women and one for men
    xx <- sex_indicators(sexvar , w)

    # compute means
    popsize.est <- colSums(xx * w)
    means.est <- colSums(xx * w * incvar) / popsize.est

    # create linearization objects of the means of women and men
    linmat <- sweep(xx , 1 , incvar , "*") - sweep(xx , 2 , means.est , "*")
    linmat <- sweep(linmat , 2 , popsize.est , "/")
    R1 <- list(value = means.est[[1]] , lin = linmat[, 1])
    R2 <- list(value = means.est[[2]] , lin = linmat[, 2])
    IGPG <- contrastinf(quote(1 - R1 / R2) , list(R1 = R1 , R2 = R2))

    # point estimate
    estimate <- IGPG$value

    # name of the estimate
    labels <- income_name(formula)

    # linearized variable
    lin <- as.matrix(IGPG$lin)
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
    attr(rval , "statistic") <- "gpg"
    class(rval) <- c("cvystat" , "svystat")
    attr(rval , "lin") <- drop(lin)
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * w
    if (linearized || influence) attr(rval , "index") <- as.numeric(seq_along(w))

    rval
  }

#' @rdname svygpg
#' @export
svygpg.svyrep.design <-
  function(formula, design, sex, na.rm = FALSE, return.replicates = FALSE, ...) {
    # check the design
    check_design(design)

    # collect wage data and sex
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]
    sexvar <- model.frame(sex , design$variables , na.action = na.pass)[[1]]

    # collect weights of the domain
    w <- as.vector(weights(design , "sampling"))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) w[is.na(incvar) | is.na(sexvar)] <- 0
    incvar[w == 0] <- 0

    # rows used by the replicates
    rows <- which(w != 0)
    y <- incvar[rows]

    # one indicator for women and one for men
    xx <- sex_indicators(sexvar , w)[rows , , drop = FALSE]

    # compute point estimate and replicates
    ComputeGpg <- function(w) {
      means <- colSums(xx * w * y) / colSums(xx * w)
      1 - means[[1]] / means[[2]]
    }
    estimate <- ComputeGpg(w[rows])
    qq <- replicate_estimates(design , w , rows , ComputeGpg)

    # name of the estimate
    labels <- income_name(formula)

    # compute variance. it is missing if less than two replicates can be computed
    variance <- matrix(NA_real_ , 1 , 1 , dimnames = list(labels , labels))
    if (sum(stats::complete.cases(qq)) > 1)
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
    attr(rval , "statistic") <- "gpg"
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

#' @rdname svygpg
#' @export
svygpg.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svygpg", design)
  }

# one indicator for women and one for men, zero outside the domain
sex_indicators <- function(sex , w) {
  labels <- c("female" , "male")
  used <- unique(as.character(sex[w != 0 & !is.na(sex)]))
  if (!all(used %in% labels) || !all(labels %in% c(levels(sex) , as.character(sex))))
    stop("sex= must be a variable with the labels 'male' and 'female'.")
  xx <- sapply(labels , function(z) 1 * (as.character(sex) == z))
  xx <- matrix(xx , ncol = 2 , dimnames = list(NULL , labels))
  xx[w == 0 , ] <- 0
  xx
}
