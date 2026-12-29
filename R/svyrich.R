#' Richness measures
#'
#' Estimate Peichl, Schaefer and Scheicher (2010) richness measures.
#'
#' @param formula a formula specifying the income variable, or several, such as \code{~ y1 + y2} (see the section \emph{Several variables})
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param type_measure A string "Cha", "FGTT1" or "FGTT2" defining the richness measure.
#' @param type_thresh type of richness threshold. If "abs" the threshold is fixed and given the value of abs_thresh; if "relq" it is given by \code{percent} times the quantile; if "relm" it is \code{percent} times the mean.
#' @param abs_thresh richness threshold if type_thresh is "abs". Either one value for everyone, or one value for each row of the design: a formula with a variable of the design, such as \code{abs_thresh = ~ z}, or a numeric vector. Use the formula when the thresholds vary by row, because the variable follows the rows of the design in domains. With \code{na.rm = TRUE}, rows with a missing threshold are dropped.
#' @param g Richness preference parameter. It must be larger than 0 with \code{type_measure = "Cha"}, between 0 and 1 with \code{"FGTT1"}, and larger than 1 with \code{"FGTT2"}.
#' @param percent the multiple of the quantile or mean used in the richness threshold definition. Defaults to \code{percent = 1.5}; i.e., 1.5 times the quantile or mean.
#' @param quantiles the quantile used in the richness threshold definition. Defaults to \code{quantiles = .5}, the median.
#' @param thresh return the richness threshold value
#' @param na.rm Should cases with missing values be dropped?
#' @param deff Return the design effect (see \code{survey::svymean})
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation has no effect on the estimate.
#' @param return.replicates Return the replicate estimates?
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.if Which form of the linearized variable should be returned? \code{"none"}, \code{"linearized"}, \code{"influence"}, \code{"hampel"} (the influence function) or \code{"rif"} (the recentered influence function). See the section \emph{Linearized variables and influence functions}.
#' @param bandwidth bandwidth of the estimated densities: \code{"robust"} (the default), \code{"N"} or \code{"n"}, which are the rules of \code{\link{h_fun}}, or a positive number, in the unit of the incomes. The default of the other functions is \code{"N"}. The rule \code{"n"} and numbers are experimental, and give a warning: they were not matched with published results. It changes the standard errors of linearized designs, not the estimates (see the section \emph{Bandwidth}).
#' @param ... in linearized designs with \code{type_thresh = "relq"}, arguments of \code{\link[survey]{oldsvyquantile}}, of which only \code{f} can change the results, and only if \code{formula} is given by its name, as in \code{formula = ~ y}. Without it, R takes \code{f} as \code{formula}. The quantiles always use \code{method = "constant"}: another \code{method} is ignored. Replicate-weighted designs ignore all these arguments
#'
#' @details with a relative threshold (\code{type_thresh = "relq"} or \code{"relm"}), which is estimated from the full sample, you must run the \code{\link{convey_prep}} function on your survey design object immediately after creating it with the \code{svydesign} or \code{svrepdesign} function or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration. With an absolute threshold, any design works.
#'
#' The function stops if the threshold is zero or negative, except for \code{type_measure = "FGTT1"} with \code{g = 0}, the proportion of rich people, which only gives a warning if a relative threshold is zero or negative.
#'
#' @section Formulas:
#' Let \eqn{y_k} be the income of person \eqn{k}, \eqn{w_k} the sampling weight, which is zero outside the domain, \eqn{\hat{N} = \sum_k w_k} the estimated population size, \eqn{D_k} an indicator that is 1 in the domain and 0 outside it, \eqn{t} the richness threshold, and \eqn{h ( y_k , t )} the richness of each person, which is zero if \eqn{y_k \leq t}. If \eqn{y_k > t}, it is \eqn{1 - ( t / y_k )^g} with \code{type_measure = "Cha"}, \eqn{[ ( y_k - t ) / y_k ]^g} with \code{"FGTT1"}, and \eqn{[ ( y_k - t ) / t ]^g} with \code{"FGTT2"}. The estimator is
#' \deqn{\hat{R} = \frac{1}{\hat{N}} \sum_k w_k h ( y_k , t )}
#' and its linearized variable is
#' \deqn{z_k = \frac{D_k}{\hat{N}} [ h ( y_k , t ) - \hat{R} ] + \hat{R}' z_k^{t}}
#' where \eqn{\hat{R}' = \sum_k w_k h_t ( y_k , t ) / \hat{N}}, and \eqn{h_t} is the derivative of \eqn{h} with respect to \eqn{t}. With \code{type_measure = "FGTT1"} and \eqn{g = 0}, the measure is the proportion of people above the threshold, and \eqn{\hat{R}' = - \hat{f} ( t )}, where \eqn{\hat{f}} is the density of the incomes of the domain (see \code{\link{h_fun}}).
#'
#' If the threshold is relative, its own linearized variable is \eqn{z_k^{t}}, computed from the full sample. With \code{type_thresh = "relq"}, it is the one of \code{\link{svyarpt}}. With \code{type_thresh = "relm"}, \eqn{t} is the product of \code{percent} (\eqn{\pi}) and the mean income of the full sample, \eqn{\hat{\mu}_F}, and \eqn{z_k^{t} = \pi ( y_k - \hat{\mu}_F ) / \hat{N}_F}, where \eqn{\hat{N}_F} is the sum of the weights of the full sample. With \code{type_thresh = "abs"}, \eqn{z_k^{t} = 0}.
#'
#' People with incomes equal to the threshold are not rich.
#'
#' With \code{type_measure = "FGTT1"} and \eqn{0 < g < 1}, \eqn{h_t} goes to infinity as the income approaches the threshold from above. If the threshold is relative and \code{g} is smaller than 0.5, one person with an income just above it can make the standard error of a linearized design much too large, and the function gives a warning. The estimate is not affected, nor is the standard error of a replicate-weighted design.
#'
#' @inheritSection linearized_variables Linearized variables and influence functions
#' @inheritSection linearized_variables Several variables
#' @inheritSection linearized_variables Incomes with many equal values
#'
#' @section Bandwidth:
#' The standard errors of linearized designs depend on an estimated density of the incomes in two cases: with \code{type_thresh = "relq"}, at the quantile and, for the headcount (\code{type_measure = "FGTT1"} with \code{g = 0}), also at the threshold; and with \code{type_thresh = "relm"}, at the threshold, only for the headcount. The other standard errors do not depend on the bandwidth, nor do the ones of replicate-weighted designs, where the bandwidth changes only the linearized variables and the design effects.
#'
#' The default is \code{"robust"}, the rule of Silverman (1986) with the interquartile range. Richness measures are often used for incomes with a heavy upper tail. The rule \code{"N"}, which is the default of the other functions, is proportional to the standard deviation. In these distributions the standard deviation can be very large, and then the standard errors are too large. With \code{"robust"}, the function gives the 24 rejection rates in Table 2 of Brzezinski (2014), within the error of the simulation, for samples of 1,000 and 5,000 people, with Pareto incomes of shape parameters 1.5, 2 and 2.5. With \code{"N"}, it gives the 18 rates for the shapes 2 and 2.5, but none of the 6 for 1.5, which is the heaviest tail. The samples of 100 and 500 people of that table were not compared.
#'
#' Agreeing with that table does not mean that the tests are good. With \code{type_measure = "FGTT2"} and these incomes, a test with a nominal level of 5\% rejects a true hypothesis in 24\% to 61\% of the samples, so the 95\% confidence intervals have the true value much less often than they should. This measure depends on a few very high incomes. With a heavy upper tail, prefer \code{"Cha"} or \code{"FGTT1"}.
#'
#' That table has a line relative to the median. With a line of 1.5 means (\code{type_thresh = "relm"}), in a simulation with samples of 1,000 people, the mean of the estimated variances of the headcount with \code{"robust"} was within 4\% of the variance of the estimates in two lognormal distributions and in the Pareto distribution of shape 2.5. With shape 1.5, neither rule is good: it was 36\% smaller with \code{"robust"}, and more than twice as large with \code{"N"}.
#'
#' Before version 1.3.0, the rule was \code{"N"}. To have the same standard errors as in those versions, use \code{bandwidth = "N"}. The two rules are described in \code{\link{h_fun}}.
#'
#' With different rules, the headcount and one minus \code{\link{svyfgt}} with \code{g = 0}, at the same relative threshold, have slightly different standard errors. They are equal if both functions have the same \code{bandwidth}.
#'
#' @return Object of class \code{cvystat}, and also \code{svystat} or, in replicate-weighted designs, \code{svrepstat}: the estimates, with the attributes \code{var}, their variance or, if there are several, their covariance matrix, and \code{statistic}, the name of the measure. The functions \code{coef}, \code{SE}, \code{vcov} and \code{confint} work on it. With \code{return.replicates = TRUE}, the result of a replicate-weighted design is a list with this object, \code{mean}, and the estimates of the replicates, \code{replicates}.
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
#' Guillaume Osier (2009). Variance estimation for complex indicators of poverty and inequality using linearization techniques.
#' \emph{Survey Research Methods}, Vol.3, No.3, pp. 167-195,
#' ISSN 1864-3361, URL \url{https://ojs.ub.uni-konstanz.de/srm/article/view/369}.
#'
#' Bernard W. Silverman (1986). \emph{Density Estimation for Statistics and Data Analysis}.
#' London: Chapman and Hall.
#'
#' @keywords survey
#'
#' @examplesIf requireNamespace("laeken", quietly = TRUE)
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
#' # higher g= parameters tend toward headcount ratio, richness threshold equal to 1.5 times the median
#' svyrich(~eqincome, des_eusilc, type_measure = "Cha" , g=3, type_thresh= "relq" )
#' # g=1 parameter computes the richness gap index, richness threshold equal to 1.5 times the median
#' svyrich(~eqincome, des_eusilc, type_measure = "Cha" , g=1, type_thresh= "relq" )
#' # higher g= parameters tend toward headcount ratio, richness threshold equal to 1.5 times the mean
#' svyrich(~eqincome, des_eusilc, type_measure = "Cha" , g=3, type_thresh= "relm" )
#' # g=1 parameter computes the richness gap index, richness threshold equal to 1.5 times the mean
#' svyrich(~eqincome, des_eusilc, type_measure = "Cha" , g=1, type_thresh= "relm" )
#'
#' # standard error with the bandwidth of the versions before 1.3.0
#' svyrich(~eqincome, des_eusilc, type_measure = "Cha" , g=1, type_thresh= "relq" , bandwidth = "N" )
#'
#' #  using svrep.design:
#' # higher g= parameters tend toward headcount ratio, richness threshold fixed
#' svyrich(~eqincome, des_eusilc_rep, type_measure = "Cha" , g=3, abs_thresh=30000 )
#' # g=1 parameter computes the richness gap index, richness threshold fixed
#' svyrich(~eqincome, des_eusilc_rep, type_measure = "Cha" , g=1, abs_thresh=30000 )
#' # higher g= parameters tend toward headcount ratio, richness threshold equal to 1.5 times the median
#' svyrich(~eqincome, des_eusilc_rep, type_measure = "Cha" , g=3, type_thresh= "relq" )
#' # g=1 parameter computes the richness gap index, richness threshold equal to 1.5 times the median
#' svyrich(~eqincome, des_eusilc_rep, type_measure = "Cha" , g=1, type_thresh= "relq" )
#' # higher g= parameters tend toward headcount ratio, richness threshold equal to 1.5 times the mean
#' svyrich(~eqincome, des_eusilc_rep, type_measure = "Cha" , g=3, type_thresh= "relm" )
#' # g=1 parameter computes the richness gap index, richness threshold equal to 1.5 times the mean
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
#' # higher g= parameters tend toward headcount ratio, richness threshold equal to 1.5 times the median
#' svyrich(~eqincome, dbd_eusilc, type_measure = "Cha" , g=3, type_thresh= "relq" )
#' # g=1 parameter computes the richness gap index, richness threshold equal to 1.5 times the median
#' svyrich(~eqincome, dbd_eusilc, type_measure = "Cha" , g=1, type_thresh= "relq" )
#' # higher g= parameters tend toward headcount ratio, richness threshold equal to 1.5 times the mean
#' svyrich(~eqincome, dbd_eusilc, type_measure = "Cha" , g=3, type_thresh= "relm" )
#' # g=1 parameter computes the richness gap index, richness threshold equal to 1.5 times the mean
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
    dots <- name_arguments(list(...) , c("type_measure" , "g" , "type_thresh"))

    if (!('g' %in% names(dots)))
      stop("g= parameter must be specified")

    check_one_number(dots[["g"]] , "g")
    if (is.na(dots[["g"]]))
      stop("g= cannot be missing.")

    if (!('type_measure' %in% names(dots)))
      stop("type_measure= parameter must be specified")

    if ('type_measure' %in% names(dots) &&
        !(dots[["type_measure"]] %in% c('Cha' , 'FGTT1' , 'FGTT2')))
      stop('type_measure= must be "Cha", "FGTT1" or "FGTT2". See ?svyrich for more detail.')

    if ('type_measure' %in% names(dots) &&
        (dots[["type_measure"]] == 'Cha') &&
        (dots[["g"]] <= 0))
      stop('type_measure="Cha" is defined for g > 0 only.')

    if ('type_measure' %in% names(dots) &&
        (dots[["type_measure"]] == 'FGTT1') &&
        ((dots[["g"]] > 1) |
         (dots[["g"]] < 0)))
      stop('type_measure="FGTT1" is defined for 0 <= g <= 1 only.')

    if ('type_measure' %in% names(dots) &&
        (dots[["type_measure"]] == 'FGTT2') &&
        (dots[["g"]] <= 1))
      stop('type_measure="FGTT2" is defined for g > 1 only.')

    if ('type_measure' %in% names(dots) &&
        (dots[["type_measure"]] == 'FGTT2'))
      warning(
        'Brzezinski (2014) warns about poor inferential performance for convex richness measures. See ?svyrich for reference.'
      )

    if ('type_thresh' %in% names(dots) &&
        !(dots[["type_thresh"]] %in% c('relq' , 'abs' , 'relm')))
      stop('type_thresh= must be "relq", "relm" or "abs". See ?svyrich for more detail.')

    check_variables(formula)

    UseMethod("svyrich", design)

  }

#' @rdname svyrich
#' @export
svyrich.survey.design <-
  function(formula ,
           design ,
           type_measure ,
           g ,
           type_thresh = "abs" ,
           abs_thresh = NULL ,
           percent = 1.5 ,
           quantiles = .50 ,
           thresh = FALSE ,
           na.rm = FALSE ,
           deff = FALSE ,
           linearized = FALSE ,
           influence = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           bandwidth = "robust" ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_bandwidth(bandwidth)
    check_relative(percent , quantiles , type_thresh)
    check_design(design , prepared = type_thresh != "abs")
    warn_experimental(bandwidth = bandwidth , matched = c("N" , "robust"))
    # the derivative of the measure goes to infinity at the threshold
    if (type_measure == "FGTT1" && g > 0 && g < 0.5 && type_thresh != "abs")
      warning(
        'with type_measure="FGTT1", 0 < g < 0.5 and a relative threshold, people with incomes just above the threshold can make the standard error much too large. compare it with the one of a replicate-weighted design. see ?svyrich.'
      )

    # collect income data, with one column for each variable
    incvar <- income_data(formula , design)

    # name of each estimate
    labels <- income_names(formula)

    # thresholds given by the user
    abs_thresh <- absolute_threshold(type_thresh , abs_thresh , design)

    # collect weights of the domain and of the full sample, with one column for each variable
    w <- matrix(weights(design , "sampling") , nrow(incvar) , length(labels))
    wf <- matrix(full_sample_weights(design) , nrow(incvar) , length(labels))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) {
      missings <- is.na(incvar)
      if (length(abs_thresh) > 1) missings <- missings | is.na(abs_thresh)
      w[missings] <- 0
      wf[missings] <- 0
    }
    incvar[wf == 0] <- 0

    # thresholds, point estimates and linearized variables
    estimate <- rep(NA_real_ , length(labels))
    lin <- matrix(0 , nrow(incvar) , length(labels) , dimnames = list(rownames(design$variables) , labels))
    thresh.value <- if (type_thresh == "abs") abs_thresh else name_values(rep(NA_real_ , length(labels)) , labels)
    for (v in seq_along(labels)) {
      # threshold, from the full sample
      th <-
        relative_threshold(incvar[, v] , wf[, v] , type_thresh , abs_thresh , percent , quantiles , design , bandwidth , ...)
      if (type_thresh != "abs") thresh.value[v] <- th$value
      check_threshold(rows_of(th$value , w[, v] != 0) , type_thresh , positive = !(type_measure == "FGTT1" && g == 0))

      # measure in the domain, and its linearized variable
      estimate[v] <- CalcRich(incvar[, v] , w[, v] , g , th$value , type_measure)
      lin[, v] <- CalcRich_IF(incvar[, v] , w[, v] , g , th , type_measure , bandwidth)
    }
    lin[wf == 0] <- 0

    # compute variance. it is missing if the estimate cannot be computed
    valid <- colSums(!is.finite(lin * wf)) == 0 & !is.na(estimate)
    variance <- matrix(NA_real_ , length(labels) , length(labels) , dimnames = list(labels , labels))
    if (any(valid))
      variance[valid , valid] <-
        linearized_variance((lin * wf)[, valid , drop = FALSE] , design)
    variance[is.nan(variance)] <- NA

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , wf , replace = identical(deff , "replace"))

    # build result object
    rval <- estimate
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- paste0(type_measure , "-" , g , "-richness measure")
    if (thresh) attr(rval , "thresh") <- thresh.value
    class(rval) <- c("cvystat" , "svystat")
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * wf
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , w , estimate , return.if , design , wf)
    if (linearized || influence || return.if != "none")
      attr(rval , "index") <-
        if (is.null(design$full_weights)) row_numbers(design$variables)
        else as.numeric(seq_len(nrow(lin)))
    if (is.character(deff) || deff) attr(rval , "deff") <- deff.estimate

    rval
  }

#' @rdname svyrich
#' @export
svyrich.svyrep.design <-
  function(formula ,
           design ,
           type_measure ,
           g ,
           type_thresh = "abs" ,
           abs_thresh = NULL ,
           percent = 1.5 ,
           quantiles = .50 ,
           thresh = FALSE ,
           na.rm = FALSE ,
           deff = FALSE ,
           linearized = FALSE ,
           return.replicates = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           bandwidth = "robust" ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_bandwidth(bandwidth)
    check_relative(percent , quantiles , type_thresh)
    check_design(design , prepared = type_thresh != "abs")
    warn_experimental(bandwidth = bandwidth , matched = c("N" , "robust"))

    # collect income data, with one column for each variable
    incvar <- income_data(formula , design)

    # name of each estimate
    labels <- income_names(formula)

    # thresholds given by the user
    abs_thresh <- absolute_threshold(type_thresh , abs_thresh , design)

    # collect weights of the domain and of the full sample, with one column for each variable
    w <- matrix(weights(design , "sampling") , nrow(incvar) , length(labels))
    wf <- matrix(full_sample_weights(design) , nrow(incvar) , length(labels))

    # treat missing values: rows with a weight of zero do not count
    missings <- is.na(incvar)
    if (length(abs_thresh) > 1) missings <- missings | is.na(abs_thresh)
    missings <- na.rm & missings
    w[missings] <- 0
    wf[missings] <- 0

    # rows used by the estimate or by a replicate
    used <- replicate_rows(design , wf , missings)
    incvar[!used] <- 0

    # measure in the domain, with the threshold of the full sample
    estimate <- rep(NA_real_ , length(labels))
    qq <- list()
    thresh.value <- if (type_thresh == "abs") abs_thresh else name_values(rep(NA_real_ , length(labels)) , labels)
    for (v in seq_along(labels)) {
      this.rep <-
        replicate_threshold_measure(
          incvar[, v] , w[, v] , wf[, v] , used[, v] , design , type_thresh , abs_thresh , percent , quantiles ,
          function(y , w , thresh) CalcRich(y , w , g , thresh , type_measure) ,
          positive = !(type_measure == "FGTT1" && g == 0)
        )
      estimate[v] <- this.rep$estimate
      qq[[v]] <- this.rep$replicates
      if (type_thresh != "abs") thresh.value[v] <- this.rep$thresh
    }
    qq <- do.call(cbind , qq)
    incvar[wf == 0] <- 0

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
        lin[, v] <-
          CalcRich_IF(
            incvar[, v] , w[, v] , g ,
            relative_threshold(incvar[, v] , wf[, v] , type_thresh , abs_thresh , percent , quantiles , design , bandwidth) , type_measure , bandwidth
          )
      lin[wf == 0] <- 0
    }

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , wf , replace = identical(deff , "replace"))

    # build result object
    rval <- estimate
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- paste0(type_measure , "-" , g , "-richness measure")
    if (thresh) attr(rval , "thresh") <- thresh.value
    class(rval) <- c("cvystat" , "svrepstat")
    if (linearized) attr(rval , "linearized") <- lin
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , w , estimate , return.if , design , wf)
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

#' @rdname svyrich
#' @export
svyrich.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svyrich", design)
  }

# estimation function. only the incomes above the threshold count.
CalcRich <- function(y , w , g , thresh , type_measure) {
  if ((anyNA(y) || anyNA(thresh)) && anyNA((y + thresh)[w != 0])) return(NA_real_)
  rich <- which(y > thresh)
  score <- CalcRich_Score(y[rich] , g , rows_of(thresh , rich) , type_measure)
  weighted_total(score , w[rich]) / sum(w)
}

# richness of each income
CalcRich_Score <- function(y , g , thresh , type_measure)
  switch(
    type_measure ,
    Cha = ifelse(y > thresh ,  1 - (thresh / y) ^ g , 0) ,
    FGTT1 = ifelse(y > thresh , (1 - thresh / y) ^ g , 0) ,
    FGTT2 = ifelse(y > thresh , (y  / thresh - 1) ^ g , 0)
  )

# linearized function. threshold is a list with the value and the linearized
# variable of the threshold.
CalcRich_IF <- function(y , w , g , threshold , type_measure , bandwidth = "robust")
  threshold_mean_linearized(
    y ,
    w ,
    CalcRich(y , w , g , threshold$value , type_measure) ,
    threshold ,
    h = function(y , thresh) CalcRich_Score(y , g , thresh , type_measure) ,
    dh = function(y , thresh)
      switch(
        type_measure ,
        Cha = ifelse(y > thresh , -(g / thresh) * (thresh / y) ^ g , 0) ,
        FGTT1 = ifelse(y > thresh , -g / y * (1 - thresh / y) ^ (g - 1) , 0) ,
        FGTT2 = ifelse(y > thresh ,
                       (-g * y / (thresh * y - thresh ^ 2)) * (y / thresh - 1) ^ g ,
                       0)
      ) ,
    # with g = 0, FGTT1 is the proportion of people above the threshold
    jump = if (type_measure == "FGTT1" && g == 0) -1 else 0 ,
    bandwidth = bandwidth
  )
