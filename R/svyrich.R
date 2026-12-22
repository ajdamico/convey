#' Richness measures
#'
#' Estimate Peichl, Schaefer and Scheicher (2010) richness measures.
#'
#' @param formula a formula specifying the income variable
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param type_measure A string "Cha", "FGTT1" or "FGTT2" defining the richness measure.
#' @param type_thresh type of richness threshold. If "abs" the threshold is fixed and given the value of abs_thresh; if "relq" it is given by \code{percent} times the quantile; if "relm" it is \code{percent} times the mean.
#' @param abs_thresh richness threshold if type_thresh is "abs". Either one value for everyone, or one value for each row of the design: a formula with a variable of the design, such as \code{abs_thresh = ~ z}, or a numeric vector. Use the formula when the thresholds vary by row, because the variable follows the rows of the design in domains. With \code{na.rm = TRUE}, rows with a missing threshold are dropped.
#' @param g Richness preference parameter.
#' @param percent the multiple of the quantile or mean used in the richness threshold definition. Defaults to \code{percent = 1.5}; i.e., 1.5 times the quantile or mean.
#' @param quantiles the quantile used used in the richness threshold definition. Defaults to \code{quantiles = .5}, the median.
#' @param thresh return the richness threshold value
#' @param na.rm Should cases with missing values be dropped?
#' @param deff Return the design effect (see \code{survey::svymean})
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation has no effect on the estimate.
#' @param return.replicates Return the replicate estimates?
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param ... passed to \code{svyarpt}
#'
#' @details you must run the \code{\link{convey_prep}} function on your survey design object immediately after creating it with the \code{svydesign} or \code{svrepdesign} function or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration.
#'
#' @return Object of class "\code{cvystat}", which are vectors with a "\code{var}" attribute giving the variance and a "\code{statistic}" attribute giving the name of the statistic.
#'
#' @author Guilherme Jacob, Djalma Pessoa and Anthony Damico
#'
#' @seealso \code{\link{svyfgt}}
#'
#' @references Michal Brzezinski (2014). Statistical Inference for Richness Measures. \emph{Applied Economics},
#' Vol. 46, No. 14, pp. 1599-1608, DOI \doi{10.1080/00036846.2014.880106}.
#'
#' Andreas Peichl, Thilo Schaefer, and Christoph Scheicher (2010). Measuring richness and poverty: A micro data
#' application to Europe and Germany. \emph{Review of Income and Wealth}, Vol. 56, No.3, pp. 597-619.
#'
#' Guillaume Osier (2009). Variance estimation for complex indicators of poverty and inequality.
#' \emph{Journal of the European Survey Research Association}, Vol.3, No.3, pp. 167-195,
#' ISSN 1864-3361, URL \url{https://ojs.ub.uni-konstanz.de/srm/article/view/369}.
#'
#' @keywords survey
#'
#' @examples
#' library(survey)
#' library(laeken)
#' data(eusilc) ; names( eusilc ) <- tolower( names( eusilc ) )
#'
#' # linearized design
#'
#' des_eusilc <- svydesign( ids = ~rb030 , strata = ~db040 ,  weights = ~rb050 , data = eusilc )
#' des_eusilc <- convey_prep( des_eusilc )
#'
#' # replicate-weighted design
#' des_eusilc_rep <- as.svrepdesign( des_eusilc , type = "bootstrap" )
#' des_eusilc_rep <- convey_prep( des_eusilc_rep )
#'
#' # concave Chakravarty richness measure
#' # higher g= parameters tend toward headcount ratio, richness threshold fixed
#' svyrich(~eqincome, des_eusilc, type_measure = "Cha" , g=3,  abs_thresh=30000)
#' # g=1 parameter computes the richness gap index, richness threshold fixed
#' svyrich(~eqincome, des_eusilc, type_measure = "Cha" , g=1,  abs_thresh=30000)
#' # higher g= parameters tend toward headcount ratio, richness threshold equal to the median
#' svyrich(~eqincome, des_eusilc, type_measure = "Cha" , g=3, type_thresh= "relq" )
#' # g=1 parameter computes the richness gap index, richness threshold equal to the median
#' svyrich(~eqincome, des_eusilc, type_measure = "Cha" , g=1, type_thresh= "relq" )
#' # higher g= parameters tend toward headcount ratio, richness threshold equal to the mean
#' svyrich(~eqincome, des_eusilc, type_measure = "Cha" , g=3, type_thresh= "relm" )
#' # g=1 parameter computes the richness gap index, richness threshold equal to the mean
#' svyrich(~eqincome, des_eusilc, type_measure = "Cha" , g=1, type_thresh= "relm" )
#'
#' #  using svrep.design:
#' # higher g= parameters tend toward headcount ratio, richness threshold fixed
#' svyrich(~eqincome, des_eusilc_rep, type_measure = "Cha" , g=3, abs_thresh=30000 )
#' # g=1 parameter computes the richness gap index, richness threshold fixed
#' svyrich(~eqincome, des_eusilc_rep, type_measure = "Cha" , g=1, abs_thresh=30000 )
#' # higher g= parameters tend toward headcount ratio, richness threshold equal to the median
#' svyrich(~eqincome, des_eusilc_rep, type_measure = "Cha" , g=3, type_thresh= "relq" )
#' # g=1 parameter computes the richness gap index, richness threshold equal to the median
#' svyrich(~eqincome, des_eusilc_rep, type_measure = "Cha" , g=1, type_thresh= "relq" )
#' # higher g= parameters tend toward headcount ratio, richness threshold equal to the mean
#' svyrich(~eqincome, des_eusilc_rep, type_measure = "Cha" , g=3, type_thresh= "relm" )
#' # g=1 parameter computes the richness gap index, richness threshold equal to the mean
#' svyrich(~eqincome, des_eusilc_rep, type_measure = "Cha" , g=1, type_thresh= "relm" )
#'
#' \dontrun{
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
#'
#' dbd_eusilc <- convey_prep( dbd_eusilc )
#'
#' # higher g= parameters tend toward headcount ratio, richness threshold fixed
#' svyrich(~eqincome, dbd_eusilc, type_measure = "Cha" , g=3, abs_thresh=30000 )
#' # g=1 parameter computes the richness gap index, richness threshold fixed
#' svyrich(~eqincome, dbd_eusilc, type_measure = "Cha" , g=1, abs_thresh=30000 )
#' # higher g= parameters tend toward headcount ratio, richness threshold equal to the median
#' svyrich(~eqincome, dbd_eusilc, type_measure = "Cha" , g=3, type_thresh= "relq" )
#' # g=1 parameter computes the richness gap index, richness threshold equal to the median
#' svyrich(~eqincome, dbd_eusilc, type_measure = "Cha" , g=1, type_thresh= "relq" )
#' # higher g= parameters tend toward headcount ratio, richness threshold equal to the mean
#' svyrich(~eqincome, dbd_eusilc, type_measure = "Cha" , g=3, type_thresh= "relm" )
#' # g=1 parameter computes the richness gap index, richness threshold equal to the mean
#' svyrich(~eqincome, dbd_eusilc, type_measure = "Cha" , g=1, type_thresh= "relm" )
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @export
svyrich <-
  function(formula, design, ...) {
    if (!('g' %in% names(list(...))))
      stop("g= parameter must be specified")

    if (!('type_measure' %in% names(list(...))))
      stop("type_measure= parameter must be specified")

    if ('type_measure' %in% names(list(...)) &&
        !(list(...)[["type_measure"]] %in% c('Cha' , 'FGTT1' , 'FGTT2')))
      stop('type_measure= must be "Cha", "FGTT1" or "FGTT2". See ?svyrich for more detail.')

    if ('type_measure' %in% names(list(...)) &&
        (list(...)[["type_measure"]] == 'Cha') &&
        (list(...)[["g"]] < 0))
      stop('type_measure="Cha" is defined for g > 0 only.')

    if ('type_measure' %in% names(list(...)) &&
        (list(...)[["type_measure"]] == 'FGTT1') &&
        ((list(...)[["g"]] > 1) |
         (list(...)[["g"]] < 0)))
      stop('type_measure="FGTT1" is defined for 0 <= g <= 1 only.')

    if ('type_measure' %in% names(list(...)) &&
        (list(...)[["type_measure"]] == 'FGTT2') &&
        (list(...)[["g"]] <= 1))
      stop('type_measure="FGTT2" is defined for g > 1 only.')

    if ('type_measure' %in% names(list(...)) &&
        (list(...)[["type_measure"]] == 'FGTT2'))
      warning(
        'Brzezinski (2014) warns about poor inferential performance for convex richness measures. See ?svyrich for reference.'
      )

    if ('type_thresh' %in% names(list(...)) &&
        !(list(...)[["type_thresh"]] %in% c('relq' , 'abs' , 'relm')))
      stop('type_thresh= must be "relq", "relm" or "abs". See ?svyrich for more detail.')

    check_one_variable(formula)

    UseMethod("svyrich", design)

  }

#' @rdname svyrich
#' @export
svyrich.survey.design <-
  function(formula,
           design,
           type_measure ,
           g,
           type_thresh = "abs",
           abs_thresh = NULL,
           percent = 1.5 ,
           quantiles = .50 ,
           thresh = FALSE ,
           na.rm = FALSE,
           deff = FALSE ,
           linearized = FALSE ,
           influence = FALSE ,
           ...) {
    # check the design
    check_design(design , full = type_thresh != "abs")

    # collect income data
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]

    # thresholds given by the user
    abs_thresh <- absolute_threshold(type_thresh , abs_thresh , design)

    # collect weights of the domain and of the full sample
    w <- as.vector(weights(design , "sampling"))
    wf <- design$full_weights

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) {
      missings <- is.na(incvar)
      if (length(abs_thresh) > 1) missings <- missings | is.na(abs_thresh)
      w[missings] <- 0
      wf[missings] <- 0
    }
    incvar[wf == 0] <- 0

    # richness threshold, from the full sample
    th <-
      relative_threshold(incvar , wf , type_thresh , abs_thresh , percent , quantiles , design , ...)

    # measure in the domain, and its linearized variable
    rich <- rich_linearized(incvar , w , th , rich_functions(type_measure , g))

    # point estimate
    estimate <- rich$value

    # name of the estimate
    labels <- income_name(formula)

    # linearized variable
    lin <- as.matrix(rich$lin)
    lin[wf == 0 , ] <- 0
    dimnames(lin) <- list(rownames(design$variables) , labels)

    # compute variance. it is missing if the estimate cannot be computed
    variance <- matrix(NA_real_ , 1 , 1 , dimnames = list(labels , labels))
    if (all(is.finite(lin * wf)) && !is.na(estimate))
      variance[] <-
        survey::svyrecvar(
          lin * wf ,
          design$cluster ,
          design$strata ,
          design$fpc ,
          postStrata = design$postStrata
        )
    variance[is.nan(variance)] <- NA

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , wf , replace = identical(deff , "replace"))

    # build result object
    rval <- as.vector(estimate)
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- paste0(type_measure, "-" , g, "-richness measure")
    if (thresh) attr(rval , "thresh") <- th$value
    class(rval) <- c("cvystat" , "svystat")
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * wf
    if (linearized || influence) attr(rval , "index") <- as.numeric(seq_along(w))
    if (is.character(deff) || deff) attr(rval , "deff") <- deff.estimate

    rval
  }

#' @rdname svyrich
#' @export
svyrich.svyrep.design <-
  function(formula,
           design,
           type_measure,
           g,
           type_thresh = "abs",
           abs_thresh = NULL,
           percent = 1.5 ,
           quantiles = .50,
           thresh = FALSE ,
           na.rm = FALSE,
           deff = FALSE ,
           linearized = FALSE ,
           return.replicates = FALSE ,
           ...) {
    # check the design
    check_design(design , full = type_thresh != "abs")

    # collect income data
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]

    # thresholds given by the user
    abs_thresh <- absolute_threshold(type_thresh , abs_thresh , design)

    # collect weights of the domain and of the full sample
    w <- as.vector(weights(design , "sampling"))
    wf <- design$full_weights[design$full_index]

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) {
      missings <- is.na(incvar)
      if (length(abs_thresh) > 1) missings <- missings | is.na(abs_thresh)
      w[missings] <- 0
      wf[missings] <- 0
    }
    incvar[wf == 0] <- 0

    # measure in the domain, with the threshold of the full sample
    funs <- rich_functions(type_measure , g)
    rep.rich <-
      replicate_threshold_measure(
        incvar , w , wf , design , type_thresh , abs_thresh , percent , quantiles ,
        function(y , w , thresh) CalcRich(y , w , thresh , funs$h)
      )

    # point estimate and replicates
    estimate <- rep.rich$estimate
    qq <- rep.rich$replicates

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
      lin <- as.matrix(rich_linearized(
        incvar , w ,
        relative_threshold(incvar , wf , type_thresh , abs_thresh , percent , quantiles , design) ,
        funs
      )$lin)
      lin[wf == 0 , ] <- 0
      dimnames(lin) <- list(rownames(design$variables) , labels)
    }

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <-
        variance / srs_variance(
          lin ,
          wf ,
          dropped = design$full_weights[-design$full_index] ,
          replace = identical(deff , "replace")
        )

    # build result object
    rval <- as.vector(estimate)
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- paste0(type_measure, "-" , g, "-richness measure")
    if (thresh) attr(rval , "thresh") <- rep.rich$thresh
    class(rval) <- c("cvystat" , "svrepstat")
    if (linearized) attr(rval , "linearized") <- lin
    if (linearized) attr(rval , "index") <- as.numeric(design$full_index)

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

#' @rdname svyrich
#' @export
svyrich.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svyrich", design)
  }

# richness of each income (h), its derivative with respect to the threshold (dh),
# and its change when a person goes from above to below the threshold (jump)
rich_functions <- function(type_measure , g) {
  switch(
    type_measure ,
    Cha = list(
      h = function(y , thresh)
        ifelse(y > thresh ,  1 - (thresh / y) ^ g , 0) ,
      dh = function(y , thresh)
        ifelse(y > thresh , -(g / thresh) * (thresh / y) ^ g , 0) ,
      jump = 0
    ) ,
    FGTT1 = list(
      h = function(y , thresh)
        ifelse(y > thresh , (1 - thresh / y) ^ g , 0) ,
      dh = function(y , thresh)
        ifelse(y > thresh , -g / y * (1 - thresh / y) ^ (g - 1) , 0) ,
      # with g = 0, it is the proportion of people above the threshold
      jump = if (g == 0) -1 else 0
    ) ,
    FGTT2 = list(
      h = function(y , thresh)
        ifelse(y > thresh , (y  / thresh - 1) ^ g , 0) ,
      dh = function(y , thresh)
        ifelse(y > thresh ,
               (-g * y / (thresh * y - thresh ^ 2)) * (y / thresh - 1) ^ g ,
               0) ,
      jump = 0
    )
  )
}

# estimation function. only the incomes above the threshold count.
CalcRich <- function(y , w , thresh , h) {
  if (anyNA(y) || anyNA(thresh)) return(NA_real_)
  rich <- which(y > thresh)
  sum(w[rich] * h(y[rich] , rows_of(thresh , rich))) / sum(w)
}

# value and linearized variable in a domain
rich_linearized <- function(y , w , threshold , funs) {
  d <- w != 0
  value <- CalcRich(y[d] , w[d] , rows_of(threshold$value , d) , funs$h)
  lin <-
    threshold_mean_linearized(y , w , value , threshold ,
                              h = funs$h , dh = funs$dh , jump = funs$jump)
  list(value = value , lin = lin)
}
