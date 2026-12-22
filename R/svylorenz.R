#' Lorenz curve
#'
#' Estimate the Lorenz curve, an inequality graph
#'
#' @param formula a formula specifying the income variable
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library.
#' @param quantiles a sequence of probabilities that defines the quantiles sum to be calculated
#' @param ci Should the confidence interval be plotted? Defaults to \code{TRUE}.
#' @param alpha a number that especifies de confidence level for the graph.
#' @param empirical Should an empirical Lorenz curve be estimated as well? Defaults to \code{FALSE}.
#' @param plot Should the Lorenz curve be plotted? Defaults to \code{TRUE}.
#' @param add Should a new curve be plotted on the current graph?
#' @param curve.col a string defining the color of the curve.
#' @param na.rm Should cases with missing values be dropped? Defaults to \code{FALSE}.
#' @param deff Return the design effect (see \code{survey::svymean})
#' @param linearized Should a matrix of linearized variables be returned? It has one row for each row of the design, with zeros where the observation is outside the domain.
#' @param influence Should a matrix of (weighted) influence functions be returned? These are the linearized variables times the sampling weights, with one row for each row of the design, as used by \code{\link{svyby.convey.design}} with \code{covmat = TRUE}. Ignored for replicate-weighted designs, which have \code{return.replicates} instead.
#' @param return.replicates Return the replicate estimates?
#' @param ... additional arguments passed to \code{plot} methods
#'
#' @details you must run the \code{\link{convey_prep}} function on your survey design object immediately after creating it with the \code{svydesign} or \code{svrepdesign} function or, if its weights are calibrated (with \code{postStratify}, \code{calibrate} or \code{rake}), immediately after the calibration.
#'
#' Notice that the 'empirical' curve is observation-based and is the one actually used to calculate the Gini index.
#' On the other hand, the quantile-based curve is used to estimate the shares, SEs and confidence intervals.
#'
#' This way, as the number of quantiles of the quantile-based function increases, the quantile-based curve approacches the observation-based curve.
#'
#' @return Object of class "\code{survey::oldsvyquantile}", which are vectors with a "\code{quantiles}" attribute giving the proportion of income below that quantile,
#' and a "\code{SE}" attribute giving the standard errors of the estimates.
#'
#' @author Guilherme Jacob, Djalma Pessoa and Anthony Damico
#'
#' @seealso \code{\link[survey]{oldsvyquantile}}
#'
#' @references Milorad Kovacevic and David Binder (1997). Variance Estimation for Measures of Income
#' Inequality and Polarization - The Estimating Equations Approach. \emph{Journal of Official Statistics},
#' Vol.13, No.1, 1997. pp. 41 58. URL \url{https://www.scb.se/contentassets/ca21efb41fee47d293bbee5bf7be7fb3/variance-estimation-for-measures-of-income-inequality-and-polarization---the-estimating-equations-approach.pdf}.
#'
#' Shlomo Yitzhaki and Robert Lerman (1989). Improving the accuracy of estimates of Gini coefficients.
#' \emph{Journal of Econometrics}, Vol.42(1), pp. 43-47, September.
#'
#' Matti Langel (2012). \emph{Measuring inequality in finite population sampling}. PhD thesis. URL \url{http://doc.rero.ch/record/29204}.
#'
#' @keywords survey
#'
#' @examples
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
#' # highlithing the difference between the quantile-based curve and the empirical version:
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
#' @importFrom grDevices adjustcolor
#' @importFrom graphics abline lines plot points polygon
#' @importFrom utils tail
#'
#' @export
svylorenz <- function(formula, design, ...) {
  check_one_variable(formula)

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
            curve.col = "red",
            ci = TRUE,
            alpha = .05,
            na.rm = FALSE ,
            deff = FALSE ,
            linearized = FALSE ,
            influence = FALSE ,
            ...) {
    # check the design
    check_design(design , prepared = FALSE)

    # collect income data
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]

    # collect weights of the domain
    w <- as.vector(weights(design , "sampling"))

    # treat missing values: rows with a weight of zero do not count
    if (na.rm) w[is.na(incvar)] <- 0
    incvar[w == 0] <- 0

    # treat remaining missing
    if (anyNA(incvar[w > 0])) return(missing_lorenz(quantiles))

    # calculate estimates
    L.p <- CalcLorenz(incvar , w , quantiles)

    # point estimates
    estimate <- L.p

    # name of each estimate
    labels <- paste0("L(" , quantiles , ")")

    # linearized variables, one column per estimate
    lin <- matrix(0 , length(w) , length(quantiles))
    for (p in seq_along(quantiles))
      lin[w > 0 , p] <- CalcLorenz_IF(incvar , w , quantiles[p])
    lin[w == 0 , ] <- 0
    dimnames(lin) <- list(rownames(design$variables) , labels)

    # compute variance. it is missing if the estimate cannot be computed
    valid <- colSums(!is.finite(lin * w)) == 0 & !is.na(estimate)
    variance <- matrix(NA_real_ , length(labels) , length(labels) , dimnames = list(labels , labels))
    if (any(valid))
      variance[valid , valid] <-
        survey::svyrecvar(
          lin[, valid , drop = FALSE] * w ,
          design$cluster ,
          design$strata ,
          design$fpc ,
          postStrata = design$postStrata
        )
    variance[is.nan(variance)] <- NA

    # compute deff
    if (is.character(deff) || deff)
      deff.estimate <- variance / srs_variance(lin , w , replace = identical(deff , "replace"))

    # build result object
    rval <- as.vector(estimate)
    names(rval) <- labels
    attr(rval , "var") <- variance
    attr(rval , "statistic") <- "lorenz"
    class(rval) <- c("cvystat" , "svystat")
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * w
    if (linearized || influence)
      attr(rval , "index") <-
        if (is.null(design$full_weights)) as.numeric(rownames(design$variables))
        else as.numeric(seq_along(w))
    if (is.character(deff) || deff) attr(rval , "deff") <- deff.estimate

    if (plot)
      plot_lorenz(
        incvar , w , quantiles , L.p , sqrt(diag(attr(rval , "var"))) ,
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
           curve.col = "red",
           ci = TRUE,
           alpha = .05,
           na.rm = FALSE ,
           deff = FALSE ,
           linearized = FALSE ,
           return.replicates = FALSE ,
           ...) {
    # check the design
    check_design(design , prepared = FALSE)

    # collect income data
    incvar <- model.frame(formula , design$variables , na.action = na.pass)[[1]]

    # collect weights of the domain
    w <- as.vector(weights(design , "sampling"))

    # treat missing values: rows with a weight of zero do not count
    missings <- na.rm & is.na(incvar)
    w[missings] <- 0

    # rows used by the replicates. without convey_prep, a row can have replicate
    # weights and a sampling weight of zero
    rows <- if (is.null(design$full_weights)) which(!missings) else which(w != 0)
    rows <- rows[order(incvar[rows])]
    y <- incvar[rows]
    incvar[w == 0] <- 0

    # treat remaining missing
    if (anyNA(incvar[w > 0])) return(missing_lorenz(quantiles))

    # compute point estimates and replicates
    ComputeLorenz <- function(w) CalcLorenz(y , w , quantiles)
    L.p <- ComputeLorenz(w[rows])
    qq <- replicate_estimates(design , w , rows , ComputeLorenz)

    # point estimates and replicates
    estimate <- L.p

    # name of each estimate
    labels <- paste0("L(" , quantiles , ")")

    # compute variance. it is missing if less than two replicates can be computed
    variance <- matrix(NA_real_ , length(labels) , length(labels) , dimnames = list(labels , labels))
    if (sum(stats::complete.cases(qq)) > 1)
      variance[] <-
        survey::svrVar(
          qq ,
          design$scale ,
          design$rscales ,
          mse = design$mse ,
          coef = as.vector(estimate)
        )

    # linearized variables, one column per estimate
    if (linearized || is.character(deff) || deff) {
      lin <- matrix(0 , length(w) , length(quantiles))
      for (p in seq_along(quantiles))
        lin[w > 0 , p] <- CalcLorenz_IF(incvar , w , quantiles[p])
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
    attr(rval , "statistic") <- "lorenz"
    class(rval) <- c("cvystat" , "svrepstat")
    if (linearized) attr(rval , "linearized") <- lin
    if (linearized)
      attr(rval , "index") <-
        if (is.null(design$full_weights)) as.numeric(rownames(design$variables))
        else as.numeric(design$full_index)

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

    if (plot)
      plot_lorenz(
        incvar , w , quantiles , L.p , sqrt(diag(stats::vcov(rval))) ,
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

# result when an income is missing in the domain
missing_lorenz <- function(quantiles) {
  variance <-
    matrix(NA ,
           ncol = length(quantiles) ,
           nrow = length(quantiles))
  rval <- rep(NA , length(quantiles))
  names(rval) <- paste0("L(" , quantiles , ")")
  attr(rval , "var") <- variance
  attr(rval , "statistic") <- "lorenz"
  class(rval) <- c("cvystat" , "svrepstat")
  rval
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

    # star new plot
    if (!add)
      do.call(svylorenzplot_wrap , plot_dots)

    # add error for special options
    if (any(c('xlim' , 'ylim' , 'col') %in% names(list(...))))
      stop(
        "xlim=, ylim=, and col= parameters are fixed within `svylorenz`.  use curve.col= to change the line color"
      )

    # add reference line
    abline(0 , 1 , ylim = c(0 , 1) , plot_dots)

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
      half.width <- se * qnorm(alpha , mean = 0 , sd = 1 , lower.tail = FALSE)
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
CalcLorenz <- function(x , w = rep(1 , length(x)) , p) {
  # filter observations
  x <- x[w > 0]
  w <- w[w > 0]

  # population totals
  # N <- sum( w )
  Y <- sum(x * w)

  # weighted partial sum
  Y.p <- wtd.psum(x, w , p)

  # lorenz ordinate estimate
  Y.p / Y

}

# function for linearized functions
CalcLorenz_IF <- function(x , w , pc) {
  # filter observations
  x <- x[w > 0]
  w <- w[w > 0]

  # population size
  N <- sum(w)
  Y <- sum(x * w)
  mu <- Y / N

  # compute interpolated quantile
  quant <- smooth.quantile(x, w , pc)

  # compute lorenz curve ordinate
  L.p <- CalcLorenz(x , w , pc)

  # compute linearized variable
  # branch on special cases
  lin <-
    if (pc %in% c(0, 1))
      rep(0 , length(w))
  else
    ((x - quant) * (x <= quant) + (pc * quant) - (x * L.p)) / Y

  # add indices
  names(lin) <- names(w)

  # retur linearized variable
  lin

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

    # partial sums
    x_1 <- c(min(x) , x[-length(x)])
    wsum <- cumsum(weights)
    wsum_1 <- wsum - weights
    alpha_k <- wsum / N
    t_k <- ((q * N) - wsum_1) / weights

    # interpolation
    smth.vec <- (x_1 + (x - x_1) * t_k)

    # find k
    k <- which((wsum_1 < (q * N)) & ((q * N) <= wsum))

    # return estimate
    return(smth.vec[k])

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
