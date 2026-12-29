#' Generalized Entropy Index Decomposition
#'
#' Estimates the group decomposition of the generalized entropy index
#'
#' @param formula a formula specifying the income variable
#' @param subgroup a formula specifying the group variable. Two variables can be crossed, such as in \code{~ region:sex}.
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param epsilon a parameter that determines the sensitivity towards inequality in the top of the distribution. Defaults to epsilon = 1.
#' @param na.rm Should cases with missing values be dropped? Observations containing missing values in income or group variables will be dropped. If \code{FALSE} and only groups are missing, the total is the one of everyone, and the two components are missing.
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
#' If the means of the groups are close, for the size of the sample, the inequality between groups is too high on average, because it cannot be negative and the random errors of the means add to it. Its standard error is too large too, and the confidence interval is not a test of equal means. In a simulation with two means 8\% apart, the estimates of samples of 2,000 people were 0.45 standard deviations too high, on average, and the mean of the estimated variances was 30\% larger than the variance of the estimates. With 10,000 people, it was 0.2 standard deviations and 7\%. Replicate-weighted designs have the same problem.
#'
#' @section Formulas:
#' Let \eqn{\hat{I}} be the generalized entropy index of the domain, with parameter \eqn{\varepsilon} (the argument \code{epsilon}), and \eqn{z_k} its linearized variable, both given in \code{\link{svygei}}. For each group \eqn{g}, let \eqn{\hat{I}_g} be the index of the people of the group, \eqn{z_{k g}} its linearized variable, \eqn{\hat{p}_g} the share of the group in the population, \eqn{\hat{s}_g} its share in the total income, and \eqn{\hat{\omega}_g = \hat{s}_g^{\varepsilon} \hat{p}_g^{1 - \varepsilon}}. The components are
#' \deqn{\hat{I}_{W} = \sum_g \hat{\omega}_g \hat{I}_g}
#' \deqn{\hat{I}_{B} = \hat{I} - \hat{I}_{W}}
#' With \eqn{z_{k g}^{\omega}} the linearized variable of \eqn{\hat{\omega}_g}, which is a function of four totals, the linearized variables of the components are
#' \deqn{z_{k}^{W} = \sum_g ( \hat{\omega}_g z_{k g} + \hat{I}_g z_{k g}^{\omega} )}
#' \deqn{z_{k}^{B} = z_k - z_{k}^{W}}
#'
#' @inheritSection linearized_variables Linearized variables and influence functions
#'
#' @section Comparison with published results:
#' The function reproduces the components within and between groups, and the index of each group, that Jenkins (2006) computed in Stata by work status for 1991, with \code{epsilon} equal to -1, 0, 1 and 2.
#'
#' That source has no standard errors of the components. They were verified through measures that were compared with published results: the estimates and the standard errors of the total and of the components are equal to the ones computed from \code{\link{svygei}}, whose standard errors reproduce the ones of Jenkins (2006), and from the estimated population and income totals of the groups, with the delta method. This was done in the full sample and in a domain.
#'
#' @return Object of class \code{cvystat}, and also \code{svystat} or, in replicate-weighted designs, \code{svrepstat}: the estimates, with the attributes \code{var}, their variance or, if there are several, their covariance matrix, and \code{statistic}, the name of the measure. The functions \code{coef}, \code{SE}, \code{vcov} and \code{confint} work on it. With \code{return.replicates = TRUE}, the result of a replicate-weighted design is a list with this object, \code{mean}, and the estimates of the replicates, \code{replicates}.
#'
#' @author Guilherme Jacob, Djalma Pessoa and Anthony Damico
#'
#' @seealso \code{\link{svygei}}
#'
#' @references Anthony F. Shorrocks (1984). Inequality decomposition by population subgroups.
#' \emph{Econometrica}, v. 52, n. 6, 1984, pp. 1369-1385.
#' DOI \doi{10.2307/1913511}.
#'
#' Stephen P. Jenkins (2006). Estimation and interpretation of measures of inequality, poverty, and social welfare using Stata.
#' \emph{North American Stata Users' Group Meetings 2006}, Boston.
#'
#' Martin Biewen and Stephen Jenkins (2003). Estimation of Generalized Entropy
#' and Atkinson Inequality Indices from Complex Survey Data. \emph{DIW Discussion Papers},
#' No.345,
#' URL \url{https://www.diw.de/documents/publikationen/73/diw_01.c.40394.de/dp345.pdf}.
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
#' des_eusilc <- convey_prep(des_eusilc)
#'
#' # replicate-weighted design
#' des_eusilc_rep <- as.svrepdesign( des_eusilc , type = "bootstrap" )
#' des_eusilc_rep <- convey_prep(des_eusilc_rep)
#'
#' # linearized design
#' svygeidec( ~eqincome , ~rb090 , subset( des_eusilc, eqincome > 0 ) , epsilon = 0 )
#' svygeidec( ~eqincome , ~rb090 , subset( des_eusilc, eqincome > 0 ) , epsilon = .5 )
#' svygeidec( ~eqincome , ~rb090 , subset( des_eusilc, eqincome > 0 ) , epsilon = 1 )
#' svygeidec( ~eqincome , ~rb090 , subset( des_eusilc, eqincome > 0 ) , epsilon = 2 )
#'
#' # replicate-weighted design
#' svygeidec( ~eqincome , ~rb090 , subset( des_eusilc_rep, eqincome > 0 ) , epsilon = 0 )
#' svygeidec( ~eqincome , ~rb090 , subset( des_eusilc_rep, eqincome > 0 ) , epsilon = .5 )
#' svygeidec( ~eqincome , ~rb090 , subset( des_eusilc_rep, eqincome > 0 ) , epsilon = 1 )
#' svygeidec( ~eqincome , ~rb090 , subset( des_eusilc_rep, eqincome > 0 ) , epsilon = 2 )
#'
#' \dontrun{
#'
#' # linearized design using a variable with missings
#' sub_des_eusilc <- subset(des_eusilc, py010n > 0 | is.na(py010n) )
#' svygeidec( ~py010n , ~rb090 , sub_des_eusilc , epsilon = 0 )
#' svygeidec( ~py010n , ~rb090 , sub_des_eusilc , epsilon = 0, na.rm = TRUE )
#' svygeidec( ~py010n , ~rb090 , sub_des_eusilc , epsilon = 1 )
#' svygeidec( ~py010n , ~rb090 , sub_des_eusilc , epsilon = 1, na.rm = TRUE )
#'
#' # replicate-weighted design using a variable with missings
#' sub_des_eusilc_rep <- subset(des_eusilc_rep, py010n > 0 | is.na(py010n) )
#' svygeidec( ~py010n , ~rb090 , sub_des_eusilc_rep , epsilon = 0 )
#' svygeidec( ~py010n , ~rb090 , sub_des_eusilc_rep , epsilon = 0, na.rm = TRUE )
#' svygeidec( ~py010n , ~rb090 , sub_des_eusilc_rep , epsilon = 1 )
#' svygeidec( ~py010n , ~rb090 , sub_des_eusilc_rep , epsilon = 1, na.rm = TRUE )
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
#' svygeidec( ~eqincome , ~rb090 , subset(dbd_eusilc, eqincome > 0) , epsilon = 0 )
#' svygeidec( ~eqincome , ~rb090 , subset(dbd_eusilc, eqincome > 0) , epsilon = .5 )
#' svygeidec( ~eqincome , ~rb090 , subset(dbd_eusilc, eqincome > 0) , epsilon = 1 )
#' svygeidec( ~eqincome , ~rb090 , subset(dbd_eusilc, eqincome > 0) , epsilon = 2 )
#'
#' # database-backed linearized design using a variable with missings
#' sub_dbd_eusilc <- subset(dbd_eusilc, py010n > 0 | is.na(py010n) )
#' svygeidec( ~py010n , ~rb090 , sub_dbd_eusilc , epsilon = 0 )
#' svygeidec( ~py010n , ~rb090 , sub_dbd_eusilc , epsilon = 0, na.rm = TRUE )
#' svygeidec( ~py010n , ~rb090 , sub_dbd_eusilc , epsilon = .5 )
#' svygeidec( ~py010n , ~rb090 , sub_dbd_eusilc , epsilon = .5, na.rm = TRUE )
#' svygeidec( ~py010n , ~rb090 , sub_dbd_eusilc , epsilon = 1 )
#' svygeidec( ~py010n , ~rb090 , sub_dbd_eusilc , epsilon = 1, na.rm = TRUE )
#' svygeidec( ~py010n , ~rb090 , sub_dbd_eusilc , epsilon = 2 )
#' svygeidec( ~py010n , ~rb090 , sub_dbd_eusilc , epsilon = 2, na.rm = TRUE )
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @export
svygeidec <-
  function(formula, subgroup, design,  ...) {
    check_one_variable(formula)
    check_one_variable(subgroup , "subgroup" , crossed = TRUE)
    UseMethod("svygeidec", design)
  }

#' @rdname svygeidec
#' @export
svygeidec.survey.design <-
  function (formula,
            subgroup,
            design,
            epsilon = 1,
            na.rm = FALSE,
            deff = FALSE ,
            linearized = FALSE ,
            influence = FALSE ,
            return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
            ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_design(design)
    check_epsilon(epsilon)

    # collect income data and groups
    incvar <- income_data(formula , design)[, 1]
    groupvar <- group_data(subgroup , design)

    # collect weights of the domain
    w <- as.vector(weights(design , "sampling"))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) w[is.na(incvar) | is.na(groupvar)] <- 0
    incvar[w == 0] <- 0

    # treat non-positive incomes
    check_gei_incomes(incvar , w)

    # one indicator for each group
    ind <- group_indicators(groupvar , w)

    # compute components and linearized variables
    dec <- geidec_linearized(incvar , w , ind , epsilon)

    # point estimates
    estimate <- dec$value

    # name of each estimate
    labels <- c("total" , "within" , "between")

    # linearized variables, one column per estimate
    lin <- as.matrix(dec$lin)
    lin[w == 0 , ] <- 0
    dimnames(lin) <- list(rownames(design$variables) , labels)

    # compute variance. it is missing if the estimate cannot be computed
    valid <- colSums(!is.finite(lin * w)) == 0 & !is.na(estimate)
    variance <- matrix(NA_real_ , length(labels) , length(labels) , dimnames = list(labels , labels))
    if (any(valid))
      variance[valid , valid] <-
        linearized_variance(lin[, valid , drop = FALSE] * w , design)
    variance[is.nan(variance)] <- NA

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , w , replace = identical(deff , "replace"))

    # build result object
    rval <- as.vector(estimate)
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "gei decomposition"
    attr(rval , "group") <- as.character(subgroup)[[2]]
    attr(rval , "epsilon") <- epsilon
    class(rval) <- c("cvystat" , "svystat")
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * w
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , w , estimate , return.if , design)
    if (linearized || influence || return.if != "none")
      attr(rval , "index") <-
        if (is.null(design$full_weights)) row_numbers(design$variables)
        else as.numeric(seq_along(w))
    if (is.character(deff) || deff) attr(rval , "deff") <- deff.estimate

    rval
  }

#' @rdname svygeidec
#' @export
svygeidec.svyrep.design <-
  function(formula,
           subgroup,
           design,
           epsilon = 1,
           na.rm = FALSE,
           deff = FALSE ,
           linearized = FALSE ,
           return.replicates = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_design(design)
    check_epsilon(epsilon)

    # collect income data and groups
    incvar <- income_data(formula , design)[, 1]
    groupvar <- group_data(subgroup , design)

    # collect weights of the domain
    w <- as.vector(weights(design , "sampling"))

    # treat missing values: rows with a weight of zero do not count
    missings <- na.rm & (is.na(incvar) | is.na(groupvar))
    w[missings] <- 0

    # rows used by the estimate or by a replicate
    used <- replicate_rows(design , w , missings)
    rows <- which(used)
    y <- incvar[rows]

    # treat non-positive incomes
    check_gei_incomes(incvar , 1 * used)
    incvar[w == 0] <- 0

    # one indicator for each group
    ind <- group_indicators(groupvar , w)
    ind.rows <- group_indicators(groupvar , 1 * used)[rows , , drop = FALSE]

    # total and between components. the within component is the residual.
    score <- CalcGEI_Score(y , epsilon)
    ComputeGeidec <- function(w , ind.rows) {
      ttl <- CalcGEI(y , w , epsilon , score)
      btw <- CalcGEI_between(y , w , ind.rows , epsilon)
      c(ttl , ttl - btw , btw)
    }

    # compute point estimates and replicates
    estimate <- ComputeGeidec(w[rows] , ind[rows , , drop = FALSE])
    qq <- replicate_estimates(design , w , rows , function(wi) ComputeGeidec(wi , ind.rows))

    # name of each estimate
    labels <- c("total" , "within" , "between")

    # compute variance. it is missing if a replicate cannot be computed
    valid <- colSums(is.na(qq)) == 0 & !is.na(estimate)
    variance <- matrix(NA_real_ , length(labels) , length(labels) , dimnames = list(labels , labels))
    if (any(valid))
      variance[valid , valid] <-
        survey::svrVar(
          qq[, valid , drop = FALSE] ,
          design$scale ,
          design$rscales ,
          mse = design$mse ,
          coef = as.vector(estimate)[valid]
        )

    # linearized variables, one column per estimate
    if (linearized || return.if != "none" || is.character(deff) || deff) {
      lin <- as.matrix(geidec_linearized(incvar , w , ind , epsilon)$lin)
      lin[w == 0 , ] <- 0
      dimnames(lin) <- list(rownames(design$variables) , labels)
    }

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , w , replace = identical(deff , "replace"))

    # build result object
    rval <- as.vector(estimate)
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "gei decomposition"
    attr(rval , "group") <- as.character(subgroup)[[2]]
    attr(rval , "epsilon") <- epsilon
    class(rval) <- c("cvystat" , "svrepstat" , "svystat")
    if (linearized) attr(rval , "linearized") <- lin
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , w , estimate , return.if , design)
    if (linearized || return.if != "none")
      attr(rval , "index") <-
        if (is.null(design$full_weights)) row_numbers(design$variables)
        else as.numeric(seq_len(nrow(lin)))

    # keep replicates
    if (return.replicates) {
      if (is.matrix(qq)) colnames(qq) <- labels
      attr(qq , "scale") <- design$scale
      attr(qq , "rscales") <- design$rscales
      attr(qq , "mse") <- design$mse
      rval <- list(mean = rval , replicates = qq)
      class(rval) <- c("cvystat" , "svrepstat" , "svystat")
    }

    # add design effect estimate
    if (is.character(deff) || deff) attr(rval , "deff") <- deff.estimate

    rval
  }

#' @rdname svygeidec
#' @export
svygeidec.DBIsvydesign <-
  function (formula, subgroup, design, ...) {
    design <- load_variables(design , formula , subgroup)
    NextMethod("svygeidec", design)
  }

check_gei_incomes <- function(y , w) {
  if (any(y[w != 0] <= 0 , na.rm = TRUE))
    stop(
      "The GEI indices are defined for strictly positive variables only.\nNegative and zero values not allowed."
    )
}

# inequality between groups
CalcGEI_between <- function(y , w , ind , epsilon) {
  y[w == 0] <- 0
  N <- sum(w)
  Y <- sum(y * w)
  N.g <- colSums(ind * w)
  Y.g <- colSums(ind * w * y)
  # ratio of the mean of each group to the overall mean. a group can have nobody in a replicate
  some <- colSums(ind * (w != 0)) > 0
  r.g <- (Y.g[some] / N.g[some]) / (Y / N)
  sum(N.g[some] * GEI_contribution(r.g , epsilon)) / N
}

# components of the decomposition and their linearized variables
geidec_linearized <- function(y , w , ind , epsilon) {
  # total
  ttl <- CalcGEI(y , w , epsilon)
  ttl.lin <- CalcGEI_IF(y , w , epsilon)

  # weight of each group in the within component
  linformula <-
    if (epsilon == 0)
      quote(N.g / N)
  else if (epsilon == 1)
    quote(Y.g / Y)
  else
    substitute(((Y.g / Y) ^ epsilon) * ((N.g / N) ^ (1 - epsilon)) , list(epsilon = epsilon))

  # within: sum of the inequality of each group times its weight
  d <- 1 * (w != 0)
  wtn <- if (ncol(ind) == 0) NA_real_ else 0
  within.lin <- rep(0 , length(y))
  for (g in seq_len(ncol(ind))) {
    wi <- ind[, g] * w
    gei.g <- CalcGEI(y , wi , epsilon)
    gei.g.lin <- CalcGEI_IF(y , wi , epsilon)
    wgt.g <-
      contrastinf(
        linformula ,
        list(
          Y.g = list(value = sum(y * wi) , lin = y * ind[, g]) ,
          Y = list(value = sum(y * w) , lin = y * d) ,
          N.g = list(value = sum(wi) , lin = ind[, g]) ,
          N = list(value = sum(w) , lin = d)
        )
      )
    wtn <- wtn + wgt.g$value * gei.g
    within.lin <- within.lin + wgt.g$value * gei.g.lin + as.vector(wgt.g$lin) * gei.g
  }

  # between (residual)
  list(value = c(ttl , wtn , ttl - wtn) ,
       lin = cbind(ttl.lin , within.lin , ttl.lin - within.lin))
}
