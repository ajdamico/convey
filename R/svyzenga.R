#' Zenga index
#'
#' Estimate the Zenga index, a measure of inequality
#'
#' @param formula a formula specifying the income variable, or several, such as \code{~ y1 + y2} (see the section \emph{Several variables})
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param na.rm Should cases with missing values be dropped?
#' @param deff Return the design effect (see \code{survey::svymean})
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation is outside the domain.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.if Which form of the linearized variable should be returned? \code{"none"}, \code{"linearized"}, \code{"influence"}, \code{"hampel"} (the influence function) or \code{"rif"} (the recentered influence function). See the section \emph{Linearized variables and influence functions}.
#' @param estimator which estimator should be used? \code{"barabesi"} (the default) is the one of Barabesi, Diana and Perri (2016), and \code{"langel"} the one of Langel and Tille (2012). See the section \emph{Formulas}.
#' @param return.replicates Return the replicate estimates?
#' @param ... future expansion
#'
#' @details this measure uses only the rows of the domain, so it works on any design. The \code{\link{convey_prep}} function is needed only for the covariances between domains (see \code{\link{svyby.convey.design}}). If you use it, run it immediately after creating the design with \code{svydesign} or \code{svrepdesign} or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration.
#'
#' Incomes can be zero, but the function stops if there are negative ones in the domain.
#'
#' @section Formulas:
#' Let \eqn{y_k} be the income of person \eqn{k}, \eqn{w_k} the sampling weight, which is zero outside the domain, \eqn{\hat{N} = \sum_k w_k} the estimated population size, and \eqn{\hat{Y} = \sum_k w_k y_k} the estimated total income. With the people of the domain sorted by income, let \eqn{H_k = \sum_{j \leq k} w_j} and \eqn{K_k = \sum_{j \geq k} w_j y_j}. With \code{estimator = "barabesi"}, the estimator is
#' \deqn{\hat{Z} = 1 - \sum_k w_k \frac{( \hat{N} - H_k ) ( \hat{Y} - K_k )}{\hat{N} H_k K_k}}
#' and its linearized variable, in the domain, is the sum of five terms:
#' \deqn{z_k = z_{1 k} + z_{2 k} + z_{3 k} + z_{4 k} + z_{5 k}}
#' \deqn{z_{1 k} = - \frac{( \hat{N} - H_k ) ( \hat{Y} - K_k )}{\hat{N} H_k K_k}}
#' \deqn{z_{2 k} = - \frac{1}{\hat{N}^2} \sum_j w_j \frac{\hat{Y} - K_j}{K_j}}
#' \deqn{z_{3 k} = - \frac{y_k}{\hat{N}} \sum_j w_j \frac{\hat{N} - H_j}{H_j K_j}}
#' \deqn{z_{4 k} = \sum_{j \geq k} w_j \frac{\hat{Y} - K_j}{H_j^2 K_j}}
#' \deqn{z_{5 k} = \frac{\hat{Y} y_k}{\hat{N}} \sum_{j \leq k} w_j \frac{\hat{N} - H_j}{H_j K_j^2}}
#'
#' With \code{estimator = "langel"}, the share of the total income that goes to the poorest is interpolated between one person and the next, and the index is the integral of the Zenga curve. For each person \eqn{j}, let \eqn{A_j = H_{j-1} y_j - ( \hat{Y} - K_j )}, with \eqn{H_0 = 0}, \eqn{B_j = \hat{Y} + A_j}, \eqn{C_j = \hat{Y} / ( \hat{N} y_j ) - \hat{Y} / B_j}, \eqn{a_j = \log ( H_j / H_{j-1} )} and \eqn{b_j = \log ( K_j / K_{j+1} )}. The estimator is
#' \deqn{\hat{Z} = \sum_j \left( \frac{A_j}{B_j} a_j + C_j b_j \right)}
#' With \eqn{I ( \cdot )} equal to 1 if the condition between the parentheses is true and to 0 otherwise, its linearized variable, in the domain, is also the sum of five terms:
#' \deqn{z_k = z_{1 k} + z_{2 k} + z_{3 k} + z_{4 k} + z_{5 k}}
#' \deqn{z_{1 k} = \hat{Y} \sum_{j > k} \frac{( y_j - y_k ) ( a_j + b_j )}{B_j^2}}
#' \deqn{z_{2 k} = - y_k \sum_j \frac{A_j ( a_j + b_j )}{B_j^2}}
#' \deqn{z_{3 k} = \sum_j \frac{A_j}{B_j} \left[ \frac{I ( j \geq k )}{H_j} - \frac{I ( j > k )}{H_{j-1}} \right]}
#' \deqn{z_{4 k} = \frac{\hat{N} y_k - \hat{Y}}{\hat{N}^2} \sum_j \frac{b_j}{y_j}}
#' \deqn{z_{5 k} = y_k \sum_j C_j \left[ \frac{I ( j \leq k )}{K_j} - \frac{I ( j < k )}{K_{j+1}} \right]}
#' For the first person, \eqn{H_{j-1}} is zero, and for the last one, \eqn{K_{j+1}} is zero. The terms with \eqn{a_j} or \eqn{1 / H_{j-1}} of the first person, and with \eqn{b_j} or \eqn{1 / K_{j+1}} of the last one, have a factor of zero and are left out. A person with no income adds \eqn{w_j / \hat{N}} to the index, in place of the terms of the sum. If there are such people, the terms with \eqn{1 / y_j} are left out for them, and the linearized variable has a sixth term:
#' \deqn{z_{6 k} = \frac{I ( y_k = 0 )}{\hat{N}} - \frac{1}{\hat{N}^2} \sum_j w_j I ( y_j = 0 )}
#'
#' The two estimators are close in large samples, and differ in how they treat people with the same income. The one of Langel and Tille does not depend on the order of the rows, gives the same linearized variable to people with the same income, and is zero if all incomes are equal. Barabesi, Diana and Perri define \eqn{H_k} and \eqn{K_k} with all the people who have the income \eqn{y_k}, so that the index would be 1 if all incomes were equal. The function does not follow them in this case: tied people enter the sums one by one, in the order of the rows, and the index of equal incomes is close to 0 in large samples. The estimate and the linearized variable with \code{estimator = "barabesi"} therefore change slightly if tied rows are sorted in another way.
#'
#' @inheritSection linearized_variables Linearized variables and influence functions
#' @inheritSection linearized_variables Several variables
#'
#' @return Object of class \code{cvystat}, and also \code{svystat} or, in replicate-weighted designs, \code{svrepstat}: the estimates, with the attributes \code{var}, their variance or, if there are several, their covariance matrix, and \code{statistic}, the name of the measure. The functions \code{coef}, \code{SE}, \code{vcov} and \code{confint} work on it. With \code{return.replicates = TRUE}, the result of a replicate-weighted design is a list with this object, \code{mean}, and the estimates of the replicates, \code{replicates}.
#'
#' @note In a simulation with simple random samples of 1,000 and 3,000 people from three populations, \code{"barabesi"} overestimated the index, by up to 0.6\%, and \code{"langel"} underestimated it, by up to 0.15\%, and \code{"barabesi"} had the smaller variance. Neither had the smaller mean squared error in all cases: \code{"langel"} did in the two populations with moderate inequality, where its bias was much smaller, and \code{"barabesi"} in the one with high inequality. The differences were small, and smaller with 3,000 people. The simulation is in \code{vignette("zenga-estimators", package = "convey")}, with code that can be run on other populations. It also shows how to average the two estimates and to compute the standard error of the average.
#'
#' In small samples or domains, and with low inequality, \code{"barabesi"} is much too high, and \code{"langel"} is the better choice. In simple random samples of 100 people from a lognormal population with an index of 0.59, \code{"barabesi"} overestimated it by 5\%, and its 95\% confidence intervals had the index in 78\% of the samples. With an index of 0.36, these numbers were 16\% and 20\%. For \code{"langel"}, which underestimated the index, they were 1\%, and 91\% in both. If everyone has the same income, the index of \code{"barabesi"} is 0.10 with 100 people with equal weights, 0.53 with 10 and 1 with 2, and the one of \code{"langel"} is 0.
#'
#' @author Djalma Pessoa, Guilherme Jacob, and Anthony Damico
#'
#' @seealso \code{\link{svygini}}
#'
#' @references Lucio Barabesi, Giancarlo Diana and Pier Francesco Perri (2016). Linearization of inequality indices in the design-based framework. Statistics, 50(5), 1161-1172.
#' DOI \doi{10.1080/02331888.2015.1135924}.
#'
#' Matti Langel and Yves Tille (2012). Inference by linearization for Zenga's new inequality index: a comparison with the Gini index.
#' Metrika, 75, 1093-1110. DOI \doi{10.1007/s00184-011-0369-1}.
#'
#' Matti Langel (2012). Measuring inequality in finite population sampling.
#' PhD thesis: Universite de Neuchatel,
#' DOI \doi{10.35662/unine-thesis-2252}.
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
#' svyzenga( ~eqincome , design = des_eusilc )
#'
#' # estimator of Langel and Tille (2012)
#' svyzenga( ~eqincome , design = des_eusilc , estimator = "langel" )
#'
#' # replicate-weighted design
#' des_eusilc_rep <- as.svrepdesign( des_eusilc , type = "bootstrap" )
#' des_eusilc_rep <- convey_prep(des_eusilc_rep)
#'
#' svyzenga( ~eqincome , design = des_eusilc_rep )
#'
#' \dontrun{
#'
#' # linearized design using a variable with missings
#' svyzenga( ~ py010n , design = des_eusilc )
#' svyzenga( ~ py010n , design = des_eusilc , na.rm = TRUE )
#' # replicate-weighted design using a variable with missings
#' svyzenga( ~ py010n , design = des_eusilc_rep )
#' svyzenga( ~ py010n , design = des_eusilc_rep , na.rm = TRUE )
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
#' svyzenga( ~ eqincome , design = dbd_eusilc )
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @export
svyzenga <-
  function(formula, design, ...) {
    check_variables(formula)
    UseMethod("svyzenga", design)
  }

#' @rdname svyzenga
#' @export
svyzenga.survey.design <-
  function(formula ,
           design ,
           na.rm = FALSE ,
           deff = FALSE ,
           linearized = FALSE ,
           influence = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           estimator = c("barabesi" , "langel") ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    estimator <- match.arg(estimator)
    check_design(design)

    # collect income data, with one column for each variable
    incvar <- income_data(formula , design)

    # name of each estimate
    labels <- income_names(formula)

    # collect weights of the domain, with one column for each variable
    w <- matrix(weights(design , "sampling") , nrow(incvar) , length(labels))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) w[is.na(incvar)] <- 0
    incvar[w == 0] <- 0

    # check for negative incomes
    if (any(incvar[w != 0] < 0 , na.rm = TRUE))
      stop(
        "The Zenga index is defined for non-negative numeric variables only."
      )

    # point estimates and linearized variables
    estimate <- rep(NA_real_ , length(labels))
    lin <- matrix(0 , nrow(incvar) , length(labels) , dimnames = list(rownames(design$variables) , labels))
    for (v in seq_along(labels)) {
      estimate[v] <- CalcZenga(incvar[, v] , w[, v] , estimator)
      lin[, v] <- CalcZenga_IF(incvar[, v] , w[, v] , estimator)
    }
    lin[w == 0] <- 0

    # compute variance. it is missing if the estimate cannot be computed
    valid <- colSums(!is.finite(lin * w)) == 0 & !is.na(estimate)
    variance <- matrix(NA_real_ , length(labels) , length(labels) , dimnames = list(labels , labels))
    if (any(valid))
      variance[valid , valid] <-
        linearized_variance((lin * w)[, valid , drop = FALSE] , design)
    variance[is.nan(variance)] <- NA

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , w , replace = identical(deff , "replace"))

    # build result object
    rval <- estimate
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "zenga"
    class(rval) <- c("cvystat" , "svystat")
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * w
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , w , estimate , return.if , design)
    if (linearized || influence || return.if != "none")
      attr(rval , "index") <-
        if (is.null(design$full_weights)) row_numbers(design$variables)
        else as.numeric(seq_len(nrow(lin)))
    if (is.character(deff) || deff) attr(rval , "deff") <- deff.estimate

    rval
  }

#' @rdname svyzenga
#' @export
svyzenga.svyrep.design <-
  function(formula ,
           design ,
           na.rm = FALSE ,
           deff = FALSE ,
           linearized = FALSE ,
           return.replicates = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           estimator = c("barabesi" , "langel") ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    estimator <- match.arg(estimator)
    check_design(design)

    # collect income data, with one column for each variable
    incvar <- income_data(formula , design)

    # name of each estimate
    labels <- income_names(formula)

    # collect weights of the domain, with one column for each variable
    w <- matrix(weights(design , "sampling") , nrow(incvar) , length(labels))

    # treat missing values: rows with a weight of zero do not count
    missings <- na.rm & is.na(incvar)
    w[missings] <- 0

    # rows used by the estimate or by a replicate
    used <- replicate_rows(design , w , missings)

    # check for negative incomes
    if (any(incvar[used] < 0 , na.rm = TRUE))
      stop(
        "The Zenga index is defined for non-negative numeric variables only."
      )

    # point estimates and replicates
    estimate <- rep(NA_real_ , length(labels))
    qq <- list()
    for (v in seq_along(labels)) {
      rows <- which(used[, v])
      rows <- rows[order(incvar[rows , v])]
      y <- incvar[rows , v]

      estimate[v] <- CalcZenga(y , w[rows , v] , estimator)
      qq[[v]] <- replicate_estimates(design , w[, v] , rows , function(wi) CalcZenga(y , wi , estimator))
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
    if (linearized || return.if != "none" || is.character(deff) || deff) {
      lin <- matrix(0 , nrow(incvar) , length(labels) , dimnames = list(rownames(design$variables) , labels))
      for (v in seq_along(labels))
        lin[, v] <- CalcZenga_IF(incvar[, v] , w[, v] , estimator)
      lin[w == 0] <- 0
    }

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , w , replace = identical(deff , "replace"))

    # build result object
    rval <- estimate
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "zenga"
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

    # add design effect estimate
    if (is.character(deff) || deff) attr(rval , "deff") <- deff.estimate

    rval
  }

#' @rdname svyzenga
#' @export
svyzenga.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svyzenga", design)
  }


# estimators of Barabesi, Diana and Perri (2016) and of Langel and Tille (2012)
CalcZenga <- function(y , w , estimator = c("barabesi" , "langel")) {
  # stop if the estimator is unknown
  estimator <- match.arg(estimator)

  # filter observation
  y <- y[w != 0]
  w <- w[w != 0]

  # nobody in the domain, or in a replicate of it
  if (length(y) == 0) return(NA_real_)

  # reorder, unless the incomes are already sorted
  if (!isFALSE(is.unsorted(y))) {
    ordy <- order(y)
    y <- y[ordy]
    w <- w[ordy]
  }

  # compute intermediate statistical functionals
  N <- sum(w)
  Tot <- sum(w * y)
  Hy <- cumsum(w)

  if (estimator == "langel") {
    # parts of the integral of the zenga curve
    parts <- langel_parts(y , w)

    # compute zenga
    sum(parts$ratio * parts$logH + parts$C * parts$logK) + sum(w[y == 0]) / N
  } else {
    Ky <- (Tot - cumsum(w * y)) + w * y

    # compute zenga
    1 - sum(w * (N - Hy) * (Tot - Ky) / (N * Hy * Ky))
  }

}

# parts of the estimator of Langel and Tille (2012, eq. 2.7) for each person, with the
# incomes sorted. the terms that are multiplied by zero for the first and for the last
# person, and the ones of people with no income, are set to zero.
langel_parts <- function(y , w) {
  n <- length(y)
  N <- sum(w)
  Tot <- sum(w * y)

  # weight of the people up to each one, and up to the previous one
  H <- cumsum(w)
  H.before <- c(0 , H[-n])

  # income of the people from each one on, and from the next one on
  K <- rev(cumsum(rev(w * y)))
  K.after <- c(K[-1] , 0)

  A <- H.before * y - c(0 , cumsum(w * y)[-n])
  B <- Tot + A
  C <- Tot / (N * y) - Tot / B
  logH <- log(H / H.before)
  # if the income of a person is a small part of K , log(K / K.after) loses precision, and
  # C is very large if the income is almost zero
  part <- w * y / K
  logK <- ifelse(part < 0.5 , -log1p(-pmin(part , 0.5)) , log(K / K.after))

  # first and last person
  logH[1] <- 0
  C[n] <- logK[n] <- 0

  # people with no income
  C[y == 0] <- logK[y == 0] <- 0

  list(A = A , B = B , C = C , ratio = A / B , logH = logH , logK = logK ,
       H = H , H.before = H.before , K = K , K.after = K.after)
}

# linearized functions of the two estimators
CalcZenga_IF <- function(y , w , estimator = c("barabesi" , "langel")) {
  # stop if the estimator is unknown
  estimator <- match.arg(estimator)

  # treat null weights
  y <- ifelse(w == 0 , 0 , y)

  # reorder observations
  ordy <- order(y)
  y <- y[ordy]
  w <- w[ordy]

  # filter observations
  w.all <- w
  y <- y[w.all != 0]
  w <- w.all[w.all != 0]

  # compute intermediate statistical functionals
  N <- sum(w)
  Tot <- sum(w * y)
  Hy <- cumsum(w)

  if (estimator == "langel") {
    parts <- langel_parts(y , w)

    # sums over the people from each one on, and after each one
    from <- function(x) rev(cumsum(rev(x)))
    after <- function(x) from(x) - x

    # derivatives with respect to the weight of each person
    logs <- (parts$logH + parts$logK) / parts$B ^ 2
    T1 <- Tot * (after(y * logs) - y * after(logs))
    T2 <- -y * sum(parts$A * logs)
    T3 <-
      from(parts$ratio / parts$H) -
      after(ifelse(parts$H.before == 0 , 0 , parts$ratio / parts$H.before))
    T4 <- (N * y - Tot) / N ^ 2 * sum(ifelse(y == 0 , 0 , parts$logK / y))
    # C / K - C / K.after of the people before each one, without the difference of two
    # numbers that are very large if an income is almost zero
    change <- ifelse(parts$K.after == 0 , 0 , -parts$C * w * y / (parts$K * parts$K.after))
    T5 <- y * (parts$C / parts$K + (cumsum(change) - change))

    # share of the people with no income
    T6 <- (y == 0) / N - sum(w[y == 0]) / N ^ 2
    lin.domain <- rowSums(cbind(T1 , T2 , T3 , T4 , T5 , T6))
  } else {
    Ky <- (Tot - cumsum(w * y)) + w * y

    # compute linearized variable
    T1 <- -(N - Hy) * (Tot - Ky) / (N * Hy * Ky)
    T2 <- -sum(w * (Tot - Ky) / Ky) / N ^ 2
    T3 <- -(y / N) * sum(w * (N - Hy) / (Hy * Ky))
    T4 <-
      sum(w * (Tot - Ky) / (Hy ^ 2 * Ky)) - cumsum(w * (Tot - Ky) / (Hy ^
                                                                           2 * Ky)) + (w * (Tot - Ky) / (Hy ^ 2 * Ky))
    T5 <- (Tot * y / N) * cumsum(w * (N - Hy) / (Hy * Ky ^ 2))
    lin.domain <- rowSums(cbind(T1 , T2 , T3 , T4 , T5))
  }

  # return linearized variable
  lin <- rep(0 , length(w.all))
  lin[w.all != 0] <- lin.domain
  lin[ordy] <- lin
  lin

}
