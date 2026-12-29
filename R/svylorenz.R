#' Lorenz curve
#'
#' Estimate the Lorenz curve, an inequality graph
#'
#' @param formula a formula specifying the income variable, or several, such as \code{~ y1 + y2} (see the section \emph{Several variables})
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param quantiles the shares of the population, between 0 and 1, at which the curve is estimated
#' @param ci Should the confidence interval be plotted? Defaults to \code{TRUE}.
#' @param alpha one minus the confidence level of the intervals in the graph. The default, \code{.05}, gives intervals of 95\%.
#' @param empirical Should an empirical Lorenz curve be estimated as well? Defaults to \code{FALSE}.
#' @param plot Should the Lorenz curve be plotted? Defaults to \code{TRUE}.
#' @param add Should a new curve be plotted on the current graph?
#' @param curve.col the color of the curve or, with several variables, a vector with one color for each. The default, \code{NULL}, is red for one variable and a different color for each of several.
#' @param na.rm Should cases with missing values be dropped? Defaults to \code{FALSE}.
#' @param deff Return the design effect (see \code{survey::svymean})
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation is outside the domain.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.if Which form of the linearized variable should be returned? \code{"none"}, \code{"linearized"}, \code{"influence"}, \code{"hampel"} (the influence function) or \code{"rif"} (the recentered influence function). See the section \emph{Linearized variables and influence functions}.
#' @param return.replicates Return the replicate estimates?
#' @param ... additional arguments passed to \code{plot} methods
#'
#' @details this measure uses only the rows of the domain, so it works on any design. The \code{\link{convey_prep}} function is needed only for the covariances between domains (see \code{\link{svyby.convey.design}}). If you use it, run it immediately after creating the design with \code{svydesign} or \code{svrepdesign} or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration.
#'
#' The empirical curve joins the points of the observations. One minus twice the area under it is the Gini coefficient of \code{\link{svygini}} with \code{estimator = "eurostat"}. The default estimator is larger by about one over the number of people in the sample, if the weights are large.
#' On the other hand, the quantile-based curve is used to estimate the shares, SEs and confidence intervals.
#'
#' This way, as the number of quantiles of the quantile-based function increases, the quantile-based curve approaches the empirical curve. With few quantiles, the area under it gives a Gini coefficient that is too low, as with grouped data (Lerman and Yitzhaki, 1989).
#'
#' The curve is a share of the total income. If negative incomes make the total zero or negative, the shares have no clear meaning, and there is no warning.
#'
#' @section Formulas:
#' Let \eqn{y_k} be the income of person \eqn{k}, \eqn{w_k} the sampling weight, which is zero outside the domain, \eqn{\hat{Y} = \sum_k w_k y_k} the estimated total income, \eqn{\hat{N} = \sum_k w_k} the estimated population size, \eqn{p} one of the \code{quantiles}, and \eqn{\hat{q}_p} the quantile of order \eqn{p}, interpolated between two observed incomes. With \eqn{\hat{Y}_p} the total income of the poorest \eqn{p \hat{N}} people, where the last person enters with the part of the weight that completes \eqn{p \hat{N}}, the estimator is
#' \deqn{\hat{L} ( p ) = \frac{\hat{Y}_p}{\hat{Y}}}
#' With \eqn{A_k} an indicator that is 1 if \eqn{y_k \leq \hat{q}_p} and 0 otherwise, its linearized variable, in the domain, is
#' \deqn{z_k = \frac{( y_k - \hat{q}_p ) A_k + p \hat{q}_p - y_k \hat{L} ( p )}{\hat{Y}}}
#'
#' It is zero for \eqn{p = 0} and \eqn{p = 1}, where the curve is known.
#'
#' @inheritSection linearized_variables Linearized variables and influence functions
#'
#' @inheritSection linearized_variables Several variables
#'
#' @section Curves of several variables:
#' With several variables, the result has the curve of each one: all the \code{quantiles} of the first variable, then the ones of the second, with names such as \code{y1.L(0.5)}. The covariances are between all of them, so \code{\link[survey]{svycontrast}} can compare two curves at the same quantile. People are sorted by each variable in its own curve. The curves are drawn in the same graph, with a legend, unless \code{add = TRUE}, which draws no legend.
#'
#' @return Object of class \code{cvystat}, and also \code{svystat} or, in replicate-weighted designs, \code{svrepstat}: the estimates, with the attributes \code{var}, their variance or, if there are several, their covariance matrix, and \code{statistic}, the name of the measure. The functions \code{coef}, \code{SE}, \code{vcov} and \code{confint} work on it. With \code{return.replicates = TRUE}, the result of a replicate-weighted design is a list with this object, \code{mean}, and the estimates of the replicates, \code{replicates}. Each estimate has the name of its quantile, such as \code{L(0.5)}.
#'
#' @author Guilherme Jacob, Djalma Pessoa and Anthony Damico
#'
#' @seealso \code{\link{svygini}}
#'
#' @references Milorad Kovacevic and David Binder (1997). Variance Estimation for Measures of Income
#' Inequality and Polarization - The Estimating Equations Approach. \emph{Journal of Official Statistics},
#' Vol.13, No.1, pp. 41-58. URL \url{https://www.scb.se/contentassets/ca21efb41fee47d293bbee5bf7be7fb3/variance-estimation-for-measures-of-income-inequality-and-polarization---the-estimating-equations-approach.pdf}.
#'
#' Robert I. Lerman and Shlomo Yitzhaki (1989). Improving the accuracy of estimates of Gini coefficients.
#' \emph{Journal of Econometrics}, Vol.42(1), pp. 43-47, September.
#'
#' Matti Langel (2012). \emph{Measuring inequality in finite population sampling}. PhD thesis. DOI \doi{10.35662/unine-thesis-2252}.
#'
#' @keywords survey
#'
#' @examplesIf requireNamespace("laeken", quietly = TRUE)
#'
#' library(survey)
#' library(laeken)
#' data(eusilc) ; names( eusilc ) <- tolower( names( eusilc ) )
#'
#' # linearized design
#' des_eusilc <- svydesign( ids = ~rb030 , strata = ~db040 ,  weights = ~rb050 , data = eusilc )
#' des_eusilc <- convey_prep( des_eusilc )
#' svylorenz( ~eqincome , des_eusilc, seq(0,1,.05), alpha = .01 )
#'
#' # replicate-weighted design
#' des_eusilc_rep <- as.svrepdesign( des_eusilc , type = "bootstrap" )
#' des_eusilc_rep <- convey_prep( des_eusilc_rep )
#'
#' svylorenz( ~eqincome , des_eusilc_rep, seq(0,1,.05), alpha = .01 )
#'
#' # two curves, and the difference between them at the median
#' des_eusilc <- update( des_eusilc , after_transfer = eqincome + 5000 )
#' curves <- svylorenz( ~eqincome + after_transfer , des_eusilc, c(.25,.5,.75) )
#' svycontrast( curves , c( "eqincome.L(0.5)" = -1 , "after_transfer.L(0.5)" = 1 ) )
#'
#' \dontrun{
#'
#' # linearized design using a variable with missings
#' svylorenz( ~py010n , des_eusilc, seq(0,1,.05), alpha = .01 )
#' svylorenz( ~py010n , des_eusilc, seq(0,1,.05), alpha = .01, na.rm = TRUE )
#' # demonstration of `curve.col=` and `add=` parameters
#' svylorenz( ~eqincome , des_eusilc, seq(0,1,.05), alpha = .05 , add = TRUE , curve.col = 'green' )
#' # replicate-weighted design using a variable with missings
#' svylorenz( ~py010n , des_eusilc_rep, seq(0,1,.05), alpha = .01 )
#' svylorenz( ~py010n , des_eusilc_rep, seq(0,1,.05), alpha = .01, na.rm = TRUE )
#'
#'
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
#' svylorenz( ~eqincome , dbd_eusilc, seq(0,1,.05), alpha = .01 )
#'
#' # highlighting the difference between the quantile-based curve and the empirical version:
#' svylorenz( ~eqincome , dbd_eusilc, seq(0,1,.5), empirical = TRUE, ci = FALSE, curve.col = "green" )
#' svylorenz( ~eqincome , dbd_eusilc, seq(0,1,.5), alpha = .01, add = TRUE )
#' legend( "topleft", c("Quantile-based", "Empirical"), lwd = c(1,1), col = c("red", "green"))
#' # as the number of quantiles increases, the difference between the curves gets smaller
#' svylorenz( ~eqincome , dbd_eusilc, seq(0,1,.01), empirical = TRUE, ci = FALSE, curve.col = "green" )
#' svylorenz( ~eqincome , dbd_eusilc, seq(0,1,.01), alpha = .01, add = TRUE )
#' legend( "topleft", c("Quantile-based", "Empirical"), lwd = c(1,1), col = c("red", "green"))
#'
#' dbRemoveTable( conn , 'eusilc' )
#'
#' dbDisconnect( conn , shutdown = TRUE )
#'
#' }
#'
#' @importFrom grDevices adjustcolor hcl.colors
#' @importFrom graphics abline legend lines plot points polygon
#' @importFrom utils tail
#'
#' @export
svylorenz <- function(formula, design, ...) {
  check_variables(formula)

  UseMethod("svylorenz", design)

}


# thanks to alex for these wrapper functions
# http://stackoverflow.com/a/37518103/1759499
svylorenzplot_wrap <-
  function(cex = 0.1 ,
           xlab = "Cumulative Population Share" ,
           ylab = "Total Income Share" ,
           ...) {
    plot(
      NULL ,
      NULL ,
      xlim = c(0 , 1) ,
      ylim = c(0 , 1) ,
      cex = cex ,
      xlab = xlab ,
      ylab = ylab ,
      ...
    )
  }

svylorenzlines_wrap <-
  function(x = x ,
           y = y ,
           pch = 16 ,
           cex = 0.1 ,
           lwd = 1 ,
           col = col ,
           ...) {
    lines(
      x ,
      y ,
      xlim = c(0 , 1) ,
      ylim = c(0 , 1) ,
      pch = pch ,
      cex = cex ,
      lwd = lwd ,
      col = col ,
      ...
    )
  }

svylorenzpoints_wrap <-
  function(x = x ,
           y = y ,
           pch = 16 ,
           cex = 0.1 ,
           lwd = 1 ,
           col = col ,
           ...) {
    points(
      x,
      y ,
      xlim = c(0 , 1) ,
      ylim = c(0 , 1) ,
      pch = pch ,
      cex = cex * 4 ,
      lwd = lwd ,
      col = col ,
      ...
    )

  }

svylorenzpolygon_wrap <-
  function(x = x ,
           y = y ,
           col = col ,
           border = NA ,
           ...) {
    polygon(x , y , col = col , border = border , ...)
  }

#' @rdname svylorenz
#' @export
svylorenz.survey.design <-
  function (formula ,
            design,
            quantiles = seq(0, 1, .1),
            empirical = FALSE,
            plot = TRUE,
            add = FALSE,
            curve.col = NULL,
            ci = TRUE,
            alpha = .05,
            na.rm = FALSE ,
            deff = FALSE ,
            linearized = FALSE ,
            influence = FALSE ,
            return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
            ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_design(design)
    check_shares(quantiles)

    # collect income data, with one column for each variable
    incvar <- income_data(formula , design)

    # name of each estimate, and the column of its variable
    variables <- income_names(formula)
    labels <- lorenz_names(variables , quantiles)
    variable <- rep(seq_along(variables) , each = length(quantiles))

    # collect weights of the domain, with one column for each variable
    w <- matrix(weights(design , "sampling") , nrow(incvar) , length(variables))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) w[is.na(incvar)] <- 0
    incvar[w == 0] <- 0

    # point estimates and linearized variables, one column per estimate
    estimate <- lapply(seq_along(variables) , function(v) CalcLorenz(incvar[, v] , w[, v] , quantiles))
    lin <- lorenz_linearized(incvar , w , quantiles)
    dimnames(lin) <- list(rownames(design$variables) , labels)

    # weights and curve of each variable, for the graph
    curves <- list(w = w , L.p = estimate)

    # one weight for each estimate. with one variable, they are the same for all
    estimate <- unlist(estimate)
    w <- if (length(variables) == 1) as.vector(w) else w[, variable , drop = FALSE]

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
    attr(rval , "statistic") <- "lorenz"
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

    if (plot)
      plot_curves(
        incvar , curves , variables , quantiles , sqrt(diag(variance)) ,
        empirical , add , curve.col , ci , alpha , ...
      )

    rval
  }

#' @rdname svylorenz
#' @export
svylorenz.svyrep.design <-
  function(formula ,
           design,
           quantiles = seq(0, 1, .1),
           empirical = FALSE,
           plot = TRUE,
           add = FALSE,
           curve.col = NULL,
           ci = TRUE,
           alpha = .05,
           na.rm = FALSE ,
           deff = FALSE ,
           linearized = FALSE ,
           return.replicates = FALSE ,
           return.if = c("none" , "linearized" , "influence" , "hampel" , "rif") ,
           ...) {
    # check the arguments and the design
    return.if <- match.arg(return.if)
    check_design(design)
    check_shares(quantiles)

    # collect income data, with one column for each variable
    incvar <- income_data(formula , design)

    # name of each estimate, and the column of its variable
    variables <- income_names(formula)
    labels <- lorenz_names(variables , quantiles)
    variable <- rep(seq_along(variables) , each = length(quantiles))

    # collect weights of the domain, with one column for each variable
    w <- matrix(weights(design , "sampling") , nrow(incvar) , length(variables))

    # treat missing values: rows with a weight of zero do not count
    missings <- na.rm & is.na(incvar)
    w[missings] <- 0

    # rows used by the estimate or by a replicate
    used <- replicate_rows(design , w , missings)

    # point estimates and replicates
    estimate <- qq <- list()
    for (v in seq_along(variables)) {
      rows <- which(used[, v])
      rows <- rows[order(incvar[rows , v])]
      y <- incvar[rows , v]

      estimate[[v]] <- CalcLorenz(y , w[rows , v] , quantiles)
      qq[[v]] <- as.matrix(replicate_estimates(design , w[, v] , rows , function(wi) CalcLorenz(y , wi , quantiles)))
    }
    qq <- do.call(cbind , qq)
    incvar[w == 0] <- 0

    # compute variance. it is missing if less than two replicates can be computed. each
    # variable only leaves out the replicates where it cannot be computed
    variance <- matrix(NA_real_ , length(labels) , length(labels) , dimnames = list(labels , labels))
    computed <- sapply(seq_along(variables) , function(v) stats::complete.cases(qq[, variable == v]))
    for (v in seq_along(variables)) for (u in seq_len(v)) {
      if (anyNA(estimate[[v]]) || anyNA(estimate[[u]]) || sum(computed[, v] & computed[, u]) < 2) next
      pair <- which(variable %in% c(u , v))
      covariances <-
        survey::svrVar(
          qq[, pair , drop = FALSE] ,
          design$scale ,
          design$rscales ,
          mse = design$mse ,
          coef = unlist(estimate)[pair]
        )
      rows <- variable[pair] == v
      variance[variable == v , variable == u] <- covariances[rows , variable[pair] == u]
      variance[variable == u , variable == v] <- covariances[variable[pair] == u , rows]
    }

    # linearized variables, one column per estimate
    if (linearized || return.if != "none" || is.character(deff) || deff) {
      lin <- lorenz_linearized(incvar , w , quantiles)
      dimnames(lin) <- list(rownames(design$variables) , labels)
    }

    # weights and curve of each variable, for the graph
    curves <- list(w = w , L.p = estimate)

    # one weight for each estimate. with one variable, they are the same for all
    estimate <- unlist(estimate)
    w <- if (length(variables) == 1) as.vector(w) else w[, variable , drop = FALSE]

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , w , replace = identical(deff , "replace"))

    # build result object
    rval <- estimate
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "lorenz"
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

    if (plot)
      plot_curves(
        incvar , curves , variables , quantiles , sqrt(diag(variance)) ,
        empirical , add , curve.col , ci , alpha , ...
      )

    rval
  }

#' @rdname svylorenz
#' @export
svylorenz.DBIsvydesign <-
  function (formula, design, ...) {
    design <- load_variables(design , formula , ...)
    NextMethod("svylorenz", design)
  }

# shares of the population. the last one of a sum, such as cumsum(rep(0.05 , 20)), can be
# larger than one only by rounding.
check_shares <- function(quantiles) {
  if (!is.numeric(quantiles) || length(quantiles) == 0 || !isTRUE(all(quantiles >= -1e-12 & quantiles <= 1 + 1e-12)))
    stop("quantiles= must be numbers between 0 and 1." , call. = FALSE)
}

# name of each estimate: the quantile or, with several variables, the variable and the quantile
lorenz_names <- function(variables , quantiles) {
  labels <- paste0("L(" , quantiles , ")")
  if (length(variables) == 1) labels
  else paste0(rep(variables , each = length(quantiles)) , "." , labels)
}

# linearized variables, with one column for each quantile of the first variable, then of
# the second, ... they are missing if the curve cannot be computed
lorenz_linearized <- function(incvar , w , quantiles) {
  lin <- lapply(seq_len(ncol(incvar)) , function(v) {
    y <- incvar[, v]
    wv <- w[, v]
    if (!any(wv > 0) || !all(is.finite(y[wv > 0])))
      return(matrix(ifelse(wv == 0 , 0 , NA_real_) , length(y) , length(quantiles)))
    matrix(sapply(quantiles , function(p) CalcLorenz_IF(y , wv , p)) , length(y) , length(quantiles))
  })
  do.call(cbind , lin)
}

# plot the curves of the variables, except the ones with missing incomes
plot_curves <-
  function(incvar ,
           curves ,
           variables ,
           quantiles ,
           se ,
           empirical ,
           add ,
           curve.col ,
           ci ,
           alpha ,
           ...) {
    n <- length(variables)
    if (is.null(curve.col)) curve.col <- if (n == 1) "red" else hcl.colors(n , "Dark 3")
    if (n > 1 && !(length(curve.col) %in% c(1 , n)))
      stop("curve.col= must have one color, or one color for each variable." , call. = FALSE)

    drawn <- which(!vapply(curves$L.p , anyNA , NA))
    for (v in drawn)
      plot_lorenz(
        incvar[, v] , curves$w[, v] , quantiles , curves$L.p[[v]] ,
        se[(v - 1) * length(quantiles) + seq_along(quantiles)] ,
        empirical , add || v != drawn[1] ,
        if (n == 1) curve.col else rep_len(curve.col , n)[v] ,
        ci , alpha , ...
      )

    if (n > 1 && !add && length(drawn) > 0)
      legend("topleft" , legend = variables[drawn] , col = rep_len(curve.col , n)[drawn] , lwd = 1 , bty = "n")
  }

# plot the curve, with its confidence intervals
plot_lorenz <-
  function(y ,
           w ,
           quantiles ,
           L.p ,
           se ,
           empirical ,
           add ,
           curve.col ,
           ci ,
           alpha ,
           ...) {
    plot_dots <- list(...)

    # remove `deff` argument sent by svyby
    plot_dots$deff <- NULL

    # add error for special options
    if (any(c('xlim' , 'ylim' , 'col') %in% names(list(...))))
      stop(
        "xlim=, ylim=, and col= parameters are fixed within `svylorenz`.  use curve.col= to change the line color"
      )

    # star new plot
    if (!add)
      do.call(svylorenzplot_wrap , plot_dots)

    # add reference line
    abline(0 , 1)

    # add empirical curve
    if (empirical) {
      empirical.lorenz <- emp.interp(y , w)
      lines_dots <- plot_dots
      lines_dots$x <- empirical.lorenz$lorenz_x
      lines_dots$y <- empirical.lorenz$lorenz_y
      lines_dots$col = curve.col
      do.call(svylorenzlines_wrap , lines_dots)
    }

    # add point estimates of ordinates
    points_dots <- plot_dots
    points_dots$x <- quantiles
    points_dots$y <- L.p
    points_dots$col <- curve.col
    do.call(svylorenzpoints_wrap , points_dots)

    # add confidence intervals
    if (ci) {
      half.width <- se * qnorm(1 - alpha / 2)
      CI.L <- as.numeric(L.p - half.width)
      CI.U <- as.numeric(L.p + half.width)
      X.Vec <-
        as.numeric(c(
          quantiles,
          tail(quantiles, 1),
          rev(quantiles),
          quantiles[1]
        ))
      Y.Vec <-
        as.numeric(c(CI.L, tail(CI.U, 1), rev(CI.U), CI.L[1]))
      polygon_dots <- plot_dots
      polygon_dots$x <- X.Vec
      polygon_dots$y <- Y.Vec
      polygon_dots$col <- adjustcolor(curve.col, alpha.f = .2)
      polygon_dots$border <- NA
      do.call(svylorenzpolygon_wrap , polygon_dots)
    }
  }

# function for point estimates
CalcLorenz <- function(y , w , p) {
  # filter observations
  y <- y[w > 0]
  w <- w[w > 0]

  # nobody in the domain, or in a replicate of it
  if (length(y) == 0) return(rep(NA_real_ , length(p)))

  # population totals
  # N <- sum( w )
  Y <- sum(y * w)

  # the shares do not exist if an income is infinite
  if (!is.finite(Y)) return(rep(NA_real_ , length(p)))

  # weighted partial sum
  Y.p <- wtd.psum(y, w , p)

  # lorenz ordinate estimate
  Y.p / Y

}

# function for linearized functions
CalcLorenz_IF <- function(y , w , p) {
  # filter observations
  w.all <- w
  y <- y[w > 0]
  w <- w[w > 0]

  # population size
  N <- sum(w)
  Y <- sum(y * w)
  mu <- Y / N

  # compute interpolated quantile
  quant <- smooth.quantile(y, w , p)

  # compute lorenz curve ordinate
  L.p <- CalcLorenz(y , w , p)

  # compute linearized variable
  # branch on special cases
  lin <-
    if (p %in% c(0, 1))
      rep(0 , length(w))
  else
    ((y - quant) * (y <= quant) + (p * quant) - (y * L.p)) / Y

  # return linearized variable, with zeros in the rows with zero weight
  lin.all <- rep(0 , length(w.all))
  lin.all[w.all > 0] <- lin
  lin.all

}

# # partial sum (1st definition):
# wtd.psum <- function (x, q = .5, weights = NULL ) {
#   indices <- weights != 0
#   x <- x[indices]
#   weights <- weights[indices]
#
#   x_thres <- wtd.qtl(x = x, q = q, weights = weights )
#
#   return( sum( weights * x * 1 * (x <= x_thres) ) )
#
# }

# partial sums (2nd definition), one for each value of q
wtd.psum <-
  function (x,
            weights = rep(1 , length(x)) ,
            q = .5) {
    # filter observations
    x <- x[weights > 0]
    weights <- weights[weights > 0]

    # reorder, unless the incomes are already sorted
    if (!isFALSE(is.unsorted(x))) {
      ordx <- order(x)
      x <- x[ordx]
      weights <- weights[ordx]
    }

    # population size
    N <- sum(weights)

    # partial sums up to each observation
    wsum <- cumsum(weights)
    xsum <- cumsum(weights * x)

    # observation where each partial sum ends, which enters with a part of its weight
    target <- pmin(pmax(q , 0) , 1) * N
    k <- pmin(findInterval(target , wsum , left.open = TRUE) + 1 , length(x))
    xsum[k] - x[k] * pmax(wsum[k] - target , 0)

  }

# quantile function:
smooth.quantile <-
  function (x ,
            weights = rep(1 , length(x)) ,
            q = .5) {
    # filter observations
    x <- x[weights > 0]
    weights <- weights[weights > 0]

    # reorder
    ordx <- order(x)
    x <- x[ordx]
    weights <- weights[ordx]

    # population size
    N <- sum(weights)

    # observation where each share ends, chosen in the same way as in wtd.psum()
    wsum <- cumsum(weights)
    target <- pmin(pmax(q , 0) , 1) * N
    k <- pmin(findInterval(target , wsum , left.open = TRUE) + 1 , length(x))

    # interpolation between its income and the previous one
    before <- x[pmax(k - 1 , 1)]
    before + (x[k] - before) * (1 - pmax(wsum[k] - target , 0) / weights[k])

  }

# empirical interpolation
emp.interp <- function(x , w) {
  # filter observations
  x <- x[w > 0]
  w <- w[w > 0]

  # reorder
  ordx <- order(x)
  x <- x[ordx]
  w <- w[ordx]

  # interpolate x and y
  data.frame(
    # lorenz_x = ( 2*cumsum(w) - w ) / ( 2*sum(w) ) , # where is this from?
    lorenz_x = cumsum(w) / sum(w) ,
    lorenz_y = cumsum(w * x) / sum(w * x) ,
    stringsAsFactors = FALSE
  )

}
