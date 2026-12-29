#' Decompositions of the Alkire-Foster multidimensional poverty measures
#'
#' Estimates the contribution of each dimension, or of each block of dimensions, to the index of \code{\link{svyafc}}, the deprivation rates of the dimensions, or the contribution of each subgroup.
#'
#' @param formula a formula with the dimensions, as given by \code{formula(md)}, which \code{\link{svyby.convey.design}} needs. In other calls, the object created by \code{\link{multidimensional}} can take its place, such as in \code{svyafcdec(md, design)}. The formula is optional if \code{md} is given by name.
#' @param type the decomposition: \code{"contribution"}, the share of each dimension in the index; \code{"raw"}, the share of the population deprived in each dimension; \code{"censored"}, the share of the population that is poor and deprived in each dimension; \code{"poor"}, the share of the poor that are deprived in each dimension; or \code{"subgroup"}, the share of each subgroup in the index.
#' @param level with \code{type = "contribution"}, \code{"dimension"} or \code{"block"}, which adds up the dimensions of each block
#' @param subgroup with \code{type = "subgroup"}, a formula with the variable that defines the subgroups, such as \code{~ region}
#' @param k the poverty cutoff, as in \code{\link{svyafc}}, but only one. Not used with \code{type = "raw"}.
#' @param g the power of the normalized gaps in the index, as in \code{\link{svyafc}}. Not used with \code{type = "raw"}, \code{"censored"} or \code{"poor"}.
#' @param count_fun a function of the count of deprivations, as in \code{\link{svyafc}}. Only with \code{type = "subgroup"}.
#' @inheritParams svyafc
#' @param x an object returned by \code{svyafcdec}
#'
#' @details
#' You must run the \code{\link{convey_prep}} function on your survey design object immediately after creating it with the \code{svydesign} or \code{svrepdesign} function.
#'
#' Each call gives one decomposition. The estimates have the names of the dimensions, of the blocks or of the subgroups, and their covariances, so they work in \code{\link{svyby.convey.design}} and \code{\link[survey]{svycontrast}}. \code{type = "subgroup"} compares each group with the total, so it is for calls outside \code{svyby}. For the index of each group, use \code{svyby} with \code{\link{svyafc}}.
#'
#' The contributions add up to 1. If the index is close to zero, they are ratios of small numbers and need care: a dimension can have a large contribution only because the others have almost no poor people deprived in them.
#'
#' If the index is 0 in the domain, the contributions do not exist: they are \code{NA}, with a warning. In a replicate-weighted design, the index can be 0 in some of the replicates. These use the contributions of the sample, and a message says how many they are. The same happens with \code{type = "poor"} if nobody is poor.
#'
#' With \code{type = "subgroup"}, people of the domain with a missing subgroup are left out, and a message says how many they are. With \code{na.rm = "keep"}, the result is \code{NA} instead.
#'
#' The function of the previous versions returned a list with all the decompositions. Here, use one call for each.
#'
#' @section Formulas:
#' With the notation of \code{\link{svyafc}}, let \eqn{s_{ij}} be \eqn{d_{ij}} if \code{g = 0} and \eqn{d_{ij} [ ( t_j - y_{ij} ) / t_j ]^g} otherwise. The raw and the censored rates of dimension \eqn{j} and its contribution are
#' \deqn{\hat{h}_j = \frac{1}{\hat{N}} \sum_i w_i d_{ij} , \qquad \hat{h}_j ( k ) = \frac{1}{\hat{N}} \sum_i w_i \rho_i d_{ij} , \qquad \hat{\phi}_j = \frac{\omega_j}{\Omega} \, \frac{\sum_i w_i \rho_i s_{ij}}{\sum_i w_i \rho_i s_i}}
#' With \code{g = 0}, the contribution is \eqn{( \omega_j / \Omega ) \hat{h}_j ( k ) / \hat{M}_0} (Alkire and others, 2015, equation 5.10). With \code{type = "poor"}, the estimate is the censored rate divided by the poverty rate, \eqn{\hat{h}_j ( k ) / \hat{H}}. The mean of these shares, weighted by \eqn{\omega_j / \Omega}, is the intensity \eqn{\hat{A}} of \code{g = 0}. The contribution of subgroup \eqn{l}, with the indicator \eqn{G_{il}}, is
#' \deqn{\hat{\phi}_l = \frac{\sum_i w_i G_{il} \rho_i s_i}{\sum_i w_i \rho_i s_i}}
#' which is its share of the population multiplied by its index and divided by the index of the total (equation 5.8).
#'
#' The raw and the censored rates are means, the other estimates are ratios of means, and so are their linearized variables. Relative thresholds add the terms described in \code{\link{svyafc}}.
#'
#' @section Experimental features:
#' The ones of \code{\link{svyafc}}. The other estimators reproduce the examples of Alkire and others (2015, tables 5.3, 5.4 and 5.6).
#'
#' @inheritSection linearized_variables Linearized variables and influence functions
#'
#' @return Object of class "\code{cvystat}", with one estimate for each dimension, block or subgroup, and a "\code{var}" attribute with their covariances. The attributes "\code{dimensions}", "\code{parameters}" and "\code{extra}" are the ones of \code{\link{svyafc}}.
#'
#' @author Guilherme Jacob, Djalma Pessoa, and Anthony Damico
#'
#' @seealso \code{\link{multidimensional}}, \code{\link{svyafc}}
#'
#' @references Sabina Alkire and James Foster (2011). Counting and multidimensional poverty measurement.
#' \emph{Journal of Public Economics}, Vol. 95, No. 7-8, pp. 476-487. DOI \doi{10.1016/j.jpubeco.2010.11.006}
#'
#' Sabina Alkire, James Foster, Suman Seth, Maria Emma Santos, Jose Manuel Roche and Paola Ballon (2015).
#' \emph{Multidimensional Poverty Measurement and Analysis}. Oxford: Oxford University Press.
#'
#' @keywords survey
#'
#' @examplesIf requireNamespace("laeken", quietly = TRUE)
#' library(survey)
#' library(laeken)
#' data(eusilc) ; names( eusilc ) <- tolower( names( eusilc ) )
#'
#' des_eusilc <- svydesign( ids = ~rb030 , strata = ~db040 ,  weights = ~rb050 , data = eusilc )
#' des_eusilc <- convey_prep( des_eusilc )
#'
#' md <-
#'   multidimensional(
#'     list( eqincome = 12000 , hy050n = 500 , pb220a = list( deprived = c( "EU" , "Other" ) ) ) ,
#'     blocks = c( "money" , "money" , "citizenship" ) ,
#'     k = 1 ,
#'     na.rm = "omit"
#'   )
#'
#' # contribution of each dimension and of each block to M0
#' svyafcdec( md , des_eusilc )
#' svyafcdec( md , des_eusilc , level = "block" )
#'
#' # people deprived in each dimension: everyone, and only the poor
#' svyafcdec( md , des_eusilc , type = "raw" )
#' censored <- svyafcdec( md , des_eusilc , type = "censored" )
#' censored
#' # with the raw rates in gray
#' plot( censored )
#'
#' # deprivations of the poor, as a share of the poor
#' svyafcdec( md , des_eusilc , type = "poor" )
#'
#' # contribution of men and women
#' svyafcdec( md , des_eusilc , type = "subgroup" , subgroup = ~ rb090 )
#'
#' # contributions of the dimensions among men and among women
#' svyby( formula( md ) , ~ rb090 , des_eusilc , svyafcdec , md = md , covmat = TRUE )
#'
#' # replicate-weighted design
#' des_eusilc_rep <- as.svrepdesign( des_eusilc , type = "bootstrap" )
#' des_eusilc_rep <- convey_prep( des_eusilc_rep )
#' svyafcdec( md , des_eusilc_rep )
#'
#' @export
svyafcdec <- function(formula , design , ...) {
  old <- intersect(names(list(...)) , c("cutoffs" , "dimw"))
  if (length(old) > 0)
    stop(
      "svyafcdec() no longer has " , paste0(old , "=" , collapse = " and ") ,
      ". create an object with the thresholds and the weights with multidimensional(), and use it in md=. see ?multidimensional."
    )
  UseMethod("svyafcdec" , design)
}

#' @rdname svyafcdec
#' @export
svyafcdec.survey.design <-
  function(formula ,
           design ,
           md ,
           type = c("contribution" , "raw" , "censored" , "poor" , "subgroup") ,
           level = c("dimension" , "block") ,
           subgroup = NULL ,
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
    dec <- afcdec_setup(md , design , match.arg(type) , match.arg(level) , subgroup , k , g , na.rm , count_fun , bandwidth)

    # point estimates and linearized variables
    means <- afc_means(dec$values , dec$w[dec$rows])
    estimate <- afcdec_estimates(means , dec)
    lin <- afcdec_linearized(dec , means , bandwidth)
    dimnames(lin) <- list(rownames(design$variables) , names(estimate))
    wf <- dec$wf

    # compute variance. it is missing if the estimate cannot be computed
    valid <- colSums(!is.finite(lin * wf)) == 0 & !is.na(estimate)
    variance <- matrix(NA_real_ , length(estimate) , length(estimate) , dimnames = list(names(estimate) , names(estimate)))
    if (any(valid))
      variance[valid , valid] <-
        survey::svyrecvar(
          (lin * wf)[, valid , drop = FALSE] ,
          design$cluster ,
          design$strata ,
          design$fpc ,
          postStrata = design$postStrata
        )
    variance[is.nan(variance)] <- NA

    # build result object
    rval <- afcdec_result(estimate , variance , dec , "svystat")
    if (linearized) attr(rval , "linearized") <- lin
    if (influence) attr(rval , "influence") <- lin * wf
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , dec$w , estimate , return.if , design , wf)
    if (linearized || influence || return.if != "none") attr(rval , "index") <- as.numeric(seq_len(nrow(lin)))
    if (is.character(deff) || deff)
      attr(rval , "deff") <- variance / srs_variance(lin , wf , replace = identical(deff , "replace"))

    rval
  }

#' @rdname svyafcdec
#' @export
svyafcdec.svyrep.design <-
  function(formula ,
           design ,
           md ,
           type = c("contribution" , "raw" , "censored" , "poor" , "subgroup") ,
           level = c("dimension" , "block") ,
           subgroup = NULL ,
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
    dec <- afcdec_setup(md , design , match.arg(type) , match.arg(level) , subgroup , k , g , na.rm , count_fun , bandwidth)

    # point estimates and replicates
    means <- afc_means(dec$values , dec$w[dec$rows])
    estimate <- afcdec_estimates(means , dec)
    qq <- afcdec_replicates(dec , design , estimate)

    # compute variance. it is missing if a replicate cannot be computed
    valid <- colSums(is.na(qq)) == 0 & !is.na(estimate)
    variance <- matrix(NA_real_ , length(estimate) , length(estimate) , dimnames = list(names(estimate) , names(estimate)))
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
      lin <- afcdec_linearized(dec , means , bandwidth)
      dimnames(lin) <- list(rownames(design$variables) , names(estimate))
    }

    # build result object
    rval <- afcdec_result(estimate , variance , dec , "svrepstat")
    if (linearized) attr(rval , "linearized") <- lin
    if (return.if != "none")
      attr(rval , return.if) <- scale_linearized(lin , dec$w , estimate , return.if , design , dec$wf)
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
      attr(rval , "deff") <- variance / srs_variance(lin , dec$wf , replace = identical(deff , "replace"))

    rval
  }

#' @rdname svyafcdec
#' @export
svyafcdec.DBIsvydesign <-
  function(formula , design , md , subgroup = NULL , ...) {
    md <- formula_dimensions(formula , if (missing(md)) NULL else md)
    design <- do.call(load_variables , c(list(design , stats::formula(md) , subgroup) , threshold_formulas(md)))
    if (inherits(design , "svyrep.design"))
      svyafcdec.svyrep.design(md , design , subgroup = subgroup , ...)
    else
      svyafcdec.survey.design(md , design , subgroup = subgroup , ...)
  }


### functions of the decompositions ----------------------------------------------

# check the arguments, and add to the output of afc_setup:
#   type     the decomposition
#   groups   matrix with one indicator for each subgroup, or NULL
#   blocks   matrix that adds up the dimensions of each block, or NULL
#   ratio    are the estimates divided by the last column of the values? it is the index or, with
#            type = "poor", the poverty rate
#   values   matrix with one column for each part (see afcdec_values)
afcdec_setup <- function(md , design , type , level , subgroup , k , g , na.rm , count_fun , bandwidth) {
  if (length(k) != 1) stop("the decompositions accept only one value of k=." , call. = FALSE)
  if (level == "block") {
    if (type != "contribution") stop('level = "block" is only for type = "contribution".' , call. = FALSE)
    if (is.null(attr(md , "blocks"))) stop("the object has no blocks. see blocks= in ?multidimensional." , call. = FALSE)
  }
  if (!is.null(count_fun) && type != "subgroup")
    stop('count_fun= is only for type = "subgroup": the contributions of the dimensions to a function of the count do not add up to the index.' , call. = FALSE)
  if ((type == "subgroup") != !is.null(subgroup))
    stop('subgroup= is needed with type = "subgroup", and is only for it.' , call. = FALSE)

  # the rates do not use the gaps, and the raw ones do not depend on who is poor
  if (type %in% c("raw" , "censored" , "poor")) g <- 0
  if (type == "raw") k <- 0

  exclude <- group <- NULL
  unknown.group <- FALSE
  if (type == "subgroup") {
    if (!inherits(subgroup , "formula")) stop("subgroup= must be a formula, such as ~ region." , call. = FALSE)
    check_one_variable(subgroup , "subgroup")
    check_design(design , prepared = TRUE , reason = "multidimensional measures need the weights of the full sample. ")
    group <- model.frame(subgroup , design$variables , na.action = na.pass)[[1]]
    exclude <- is.na(group)
    people <- sum(exclude & weights(design , "sampling") != 0)
    keep <- identical(if (is.na(na.rm)) attr(md , "na.rm") else check_na(na.rm) , "keep")
    unknown.group <- keep && people > 0
    if (people > 0 && !keep) message(people , " people with a missing subgroup were left out.")
  }

  dec <- afc_setup(md , design , k , g , na.rm , count_fun , bandwidth , exclude = exclude)
  if (unknown.group) dec$unknown <- TRUE
  dec$type <- type
  dec$level <- level
  dec$ratio <- type %in% c("contribution" , "poor" , "subgroup")
  if (type == "subgroup") {
    groups <- group_indicators(group , dec$w)
    dec$groups <- groups[dec$rows , , drop = FALSE]
  }
  if (level == "block") {
    blocks <- attr(md , "blocks")
    dec$blocks <- outer(unname(blocks) , unique(unname(blocks)) , "==") * 1
    colnames(dec$blocks) <- unique(blocks)
  }
  dec$labels <- if (type == "subgroup") colnames(dec$groups) else names(md)
  dec$values <- afcdec_values(dec , dec$dep , dec$gaps)
  if (dec$unknown) dec$values[] <- NA_real_
  # raw rates, to compare with the censored ones in the graph
  if (type == "censored") dec$raw <- if (dec$unknown) NULL else afc_means(1 * dec$dep , dec$w[dec$rows])
  dec
}

# the values whose means give the parts, for all the rows of the domain. in the
# contributions, the last column is the score, whose mean is the index. with type = "poor", it
# says who is poor
afcdec_values <- function(dec , dep , gaps) {
  if (dec$type == "raw") return(1 * dep)
  parts <- afc_parts(dec , dep , gaps)
  index <- afc_values(dec , parts$count , parts$score)
  poor <- index[, 1]
  if (dec$type == "censored") return(poor * dep)
  if (dec$type == "poor") return(cbind(poor * dep , poor))
  if (dec$type == "subgroup") return(cbind(index[, 3] * dec$groups , index[, 3]))
  each <- if (dec$g > 0) gaps else 1 * dep
  cbind(poor * sweep(each , 2 , dec$omega , "*") , index[, 3])
}

# from the means to the estimates, with a warning if the contributions do not exist
afcdec_estimates <- function(means , dec) {
  if (dec$ratio) {
    total <- means[length(means)]
    if (!is.na(total) && total == 0)
      warning(
        if (dec$type == "poor") "nobody is poor in this domain, so the shares of the poor do not exist and are NA."
        else "the index is 0 in this domain, so the contributions do not exist and are NA." ,
        call. = FALSE
      )
    means <- means[-length(means)] / total
  }
  means[is.nan(means)] <- NA
  names(means) <- dec$labels
  if (!is.null(dec$blocks)) means <- stats::setNames(drop(means %*% dec$blocks) , colnames(dec$blocks))
  means
}

# linearized variables of the estimates, with one row for each row of the design
afcdec_linearized <- function(dec , means , bandwidth = "N") {
  lin <- matrix(0 , length(dec$w) , length(means))
  if (dec$unknown || length(dec$rows) == 0) {
    lin[] <- NA_real_
  } else {
    w <- dec$w[dec$rows]
    lin[dec$rows ,] <- sweep(dec$values , 2 , means) / sum(w)
    for (v in names(dec$relative)) {
      th <- dec$relative[[v]]
      lin <- lin + outer(th$lin , afcdec_slope(dec , v , th$value , w , bandwidth))
    }
  }
  if (dec$ratio) {
    last <- length(means)
    parts <- seq_len(last - 1)
    lin <- (lin[, parts , drop = FALSE] - outer(lin[, last] , means[parts] / means[last])) / means[last]
  }
  if (!dec$unknown) lin[dec$wf == 0 ,] <- 0
  if (!is.null(dec$blocks)) lin <- lin %*% dec$blocks
  lin
}

# derivative of the means with respect to the threshold of dimension v (see afc_slope)
afcdec_slope <- function(dec , v , thresh , w , bandwidth) {
  known <- !dec$data$missing[dec$rows , v]
  y <- dec$data$x[[v]][dec$rows]
  N <- sum(w)

  # everyone with and without the deprivation in v, the other dimensions as they are. at
  # the threshold, the gap is zero
  with <- without <- dec$dep
  with[, v] <- TRUE
  without[, v] <- FALSE
  gaps <- dec$gaps
  if (dec$g > 0) gaps[, v] <- 0
  jump <- afcdec_values(dec , with , gaps) - afcdec_values(dec , without , gaps)
  slope <- drop(crossprod(jump[known , , drop = FALSE] , afc_kernel(y[known] , w[known] , N , thresh , bandwidth)))

  # the gaps of the poor grow with the threshold
  if (dec$g > 0) {
    dgap <- rep(0 , length(y))
    dgap[known] <- afc_gap_slope(y[known] , thresh , dec$dep[known , v] , dec$g)
    poor <- dec$dep %*% dec$omega
    poor <- afc_values(dec , drop(poor) , 0 * drop(poor))[, 1]
    growth <- sum(w * poor * dec$omega[[v]] * dgap) / N
    last <- length(slope)
    slope[last] <- slope[last] + growth
    if (dec$type == "contribution") {
      j <- match(v , colnames(dec$dep))
      slope[j] <- slope[j] + growth
    } else {
      slope[-last] <- slope[-last] + drop(crossprod(dec$groups , w * poor * dec$omega[[v]] * dgap)) / N
    }
  }
  slope
}

# estimates of each replicate, with one row for each. where the index is 0, the
# contributions are the ones of the sample (see afc_replicates)
afcdec_replicates <- function(dec , design , estimate) {
  relative <- names(dec$relative)
  n <- ncol(dec$values)

  if (dec$unknown) {
    means <- matrix(0 , ncol(design$repweights) , n)
  } else if (length(relative) == 0) {
    means <- replicate_estimates(design , dec$w , dec$rows , function(wi) afc_means(dec$values , wi))
  } else {
    rows <- which(dec$wf != 0)
    domain <- match(dec$rows , rows)
    thresholds <- afc_threshold_functions(dec , rows)
    means <- replicate_estimates(design , dec$wf , rows , function(wi) {
      dep <- dec$dep
      gaps <- dec$gaps
      for (v in relative) {
        th <- thresholds[[v]](wi)
        y <- dec$data$x[[v]][dec$rows]
        poor <- is_poor(y , th , dec$data$specs[[v]]$strict)
        poor[is.na(poor)] <- FALSE
        dep[, v] <- poor
        if (dec$g > 0) gaps[, v] <- afc_gap(y , th , poor , dec$g)
      }
      afc_means(afcdec_values(dec , dep , gaps) , wi[domain])
    })
  }
  # with one estimate, replicate_estimates gives a vector
  means <- matrix(means , ncol = n)

  if (dec$ratio) {
    total <- means[, n]
    zero <- !is.na(total) & total == 0
    means <- means[, -n , drop = FALSE] / total
    if (!is.null(dec$blocks)) means <- means %*% dec$blocks
    # if they do not exist in the sample either, their variance is missing
    exists <- !anyNA(estimate)
    means[zero ,] <- rep(if (exists) estimate else 0 * estimate , each = sum(zero))
    if (!exists) means[zero ,] <- 0
    if (exists && any(zero))
      message(
        if (dec$type == "poor") "nobody is poor in " else "the index is 0 in " , sum(zero) , " of " , length(zero) ,
        " replicates, which use the " , if (dec$type == "poor") "shares" else "contributions" , " of the sample."
      )
  }
  colnames(means) <- names(estimate)
  means
}

afcdec_result <- function(estimate , variance , dec , type) {
  rval <- afc_result(estimate , variance , dec , type)
  class(rval)[1] <- "cvyafcdec"
  p <- attr(rval , "parameters")
  attr(rval , "parameters") <- c(p , list(type = dec$type , level = dec$level))
  extra <- attr(rval , "extra")
  if (!is.null(dec$raw)) extra$raw <- stats::setNames(dec$raw , names(estimate))
  attr(rval , "extra") <- extra
  rval
}

#' @export
print.cvyafcdec <- function(x , digits = 4 , ...) {
  whole <- x
  if (is.list(x)) x <- x[[1]]
  p <- attr(x , "parameters")
  index <- if (!is.null(p$count_fun)) "the index" else paste0("M" , number(p$g))
  cat(
    switch(
      p$type ,
      contribution = paste0("Contribution of each " , p$level , " to " , index) ,
      raw = "People deprived in each dimension" ,
      censored = "People poor and deprived in each dimension" ,
      poor = "Share of the poor deprived in each dimension" ,
      subgroup = paste("Contribution of each subgroup to" , index)
    ) ,
    if (p$type != "raw") paste0(", poor: " , poor_rule(p$k , p$weights)) ,
    "\n\n" , sep = ""
  )
  m <- cbind(coef = coef(x) , SE = sqrt(diag(as.matrix(attr(x , "var")))))
  if (!is.null(attr(whole , "deff"))) m <- cbind(m , DEff = diag(as.matrix(attr(whole , "deff"))))
  raw <- attr(x , "extra")$raw
  if (!is.null(raw)) m <- cbind(m , raw = raw)
  print(m , digits = digits)
  if (!is.null(raw)) cat("\nraw: everyone deprived in the dimension, poor or not\n")
  print_afc_notes(x)
  invisible(whole)
}
