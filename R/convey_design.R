#' prepare svydesign and svyrep.design objects for the convey package
#'
#' stores the full-sample weights within the design, so that functions that need the whole sample (such as a poverty threshold defined on the whole population) still have it after the design is subsetted.
#'
#' @param design a survey design object of the library survey, created with \code{svydesign}, \code{svrepdesign} or \code{as.svrepdesign}.
#'
#' @return the same survey object, with class \code{convey.design} added to its classes, and with:
#' \item{full_weights}{the weights of the full sample, which do not change when the design is subsetted.}
#' \item{full_index}{in replicate-weighted designs only, the positions of the rows of the design in the full sample (see \code{\link{subset.convey.design}}).}
#' The attribute \code{full_design} is kept for compatibility with earlier versions. It is a list with the \code{repweights}, \code{scale} and \code{rscales} of a replicate-weighted design, and an empty list for other designs. It is not a copy of the design.
#'
#' @author Djalma Pessoa, Anthony Damico, and Guilherme Jacob
#'
#' @details
#' Run this function right after creating the design with \code{svydesign} or \code{svrepdesign} and before any \code{subset}. If the weights are calibrated with \code{\link[survey]{postStratify}}, \code{\link[survey]{calibrate}} or \code{\link[survey]{rake}}, run it right after the calibration. The functions of this package stop with an error if the weights of the design were changed after \code{convey_prep}.
#'
#' After \code{convey_prep}, a domain is defined by its weights: \code{subset} keeps every row of the full sample, and sets to zero the weights of the rows outside the domain. See \code{\link{subset.convey.design}}.
#'
#' If the replicate weights of the design already include the sampling weights (\code{combined.weights = TRUE}), they are divided by the sampling weights, and the design is stored with \code{combined.weights = FALSE}. The estimates and the variances are the same. Rows with a sampling weight of zero get replicate weights of zero.
#'
#' @seealso \code{\link{subset.convey.design}}, \code{\link{svyby.convey.design}}
#'
#' @keywords survey
#'
#' @examples
#'
#' library(survey)
#' library(laeken)
#' data(eusilc) ; names( eusilc ) <- tolower( names( eusilc ) )
#'
#' # convey_prep must be run as soon as the design has been created
#' des_eusilc <- svydesign( ids = ~rb030 , strata = ~db040 ,  weights = ~rb050 , data = eusilc )
#' des_eusilc <- convey_prep( des_eusilc )
#'
#' # the poverty threshold of the whole population is used in the domain
#' sub_eusilc <- subset( des_eusilc , age > 20 )
#' svyarpr( ~ eqincome , sub_eusilc )
#'
#' # if the design is calibrated, convey_prep must be run right after the calibration
#' pop_sex <- data.frame( rb090 = c( "male" , "female" ) , Freq = c( 4000000 , 4200000 ) )
#' cal_eusilc <- svydesign( ids = ~rb030 , strata = ~db040 ,  weights = ~rb050 , data = eusilc )
#' cal_eusilc <- postStratify( cal_eusilc , ~ rb090 , pop_sex )
#' cal_eusilc <- convey_prep( cal_eusilc )
#' svyarpr( ~ eqincome , subset( cal_eusilc , age > 20 ) )
#'
#' # # # INCORRECT usage example # # #
#' des_eusilc <- svydesign( ids = ~rb030 , strata = ~db040 ,  weights = ~rb050 , data = eusilc )
#' sub_eusilc <- subset( des_eusilc , age > 20 )
#' sub_eusilc <- convey_prep( sub_eusilc )
#' # since convey_prep() was run after the subset, the people aged 20 or less are not
#' # in the design, and the poverty threshold is not the one of the whole population
#' svyarpr( ~ eqincome , sub_eusilc )
#' # # # end of INCORRECT usage example # # #
#'
#' @export
convey_prep <- function(design) {

  if (inherits(design , "svyrep.design")) {

    # weights given as a data frame become a vector
    if (is.data.frame(design$pweights)) design$pweights <- design$pweights[[1]]

    # replicate weights are stored as factors that multiply the sampling weights
    if (design$combined.weights) design <- split_combined_weights(design)

    design$full_weights <- as.vector(weights(design , "sampling"))
    design$full_index <- seq_along(design$full_weights)

    full_design <-
      list(
        repweights = design$repweights ,
        scale = design$scale ,
        rscales = design$rscales
      )

  } else {

    if (is.null(design$prob))
      stop("design= must be an object created by the svydesign() or svrepdesign() functions of the survey package.")

    design$full_weights <- as.vector(weights(design , "sampling"))

    full_design <- list()

  }

  attr(design , "full_design") <- full_design

  class(design) <- c("convey.design" , setdiff(class(design) , "convey.design"))

  design
}


# divide combined replicate weights by the sampling weights
split_combined_weights <- function(design) {

  pw <- weights(design , "sampling")
  compressed <- inherits(design$repweights , "repweights_compressed")
  rw <- unclass(as.matrix(design$repweights))

  if (any(rw[pw == 0 , ] != 0))
    warning(
      "rows with a sampling weight of zero have replicate weights different from zero. these replicate weights are set to zero."
    )

  rw <- rw / pw
  rw[pw == 0 , ] <- 0

  design$repweights <- if (compressed) survey::compressWeights(rw) else rw
  design$combined.weights <- FALSE

  design
}


# turn the row selector of `[` into row numbers. missing values select no row.
row_positions <- function(design , i) {
  if (is.character(i)) i <- match(i , rownames(design$variables))
  pos <- seq_along(weights(design , "sampling"))[i]
  pos[!is.na(pos)]
}


# keep only the rows of a domain, by setting the other weights to zero
zero_weights <- function(design , rows) {
  outside <- rep(TRUE , length(weights(design , "sampling")))
  outside[rows] <- FALSE

  if (inherits(design , "svyrep.design")) {
    pw <- weights(design , "sampling")
    pw[outside] <- 0
    design$pweights <- pw
    # recomputed by survey::degf when needed
    if (is.null(attr(design$degf , "set-by-user"))) design$degf <- NULL
  } else {
    design$prob[outside] <- Inf
  }

  design
}


#' subset survey designs prepared with convey_prep
#'
#' selects a domain of a survey design object prepared with \code{\link{convey_prep}}.
#'
#' @param x a survey design object prepared with \code{\link{convey_prep}}
#' @param subset an expression that specifies the domain
#' @param i the rows to select
#' @param j the columns to select
#' @param drop not used
#' @param ... not used
#'
#' @details
#' \code{subset} never drops rows. Rows outside the domain stay in the design with a weight of zero, so that the functions that need the whole sample still have it. The estimates, the standard errors and the degrees of freedom are the ones of the domain, also for functions of the \code{survey} package such as \code{\link[survey]{svymean}}. Rows where the expression is missing are outside the domain. The subset of a subset is the intersection of the two domains.
#'
#' For designs created with \code{svydesign}, \code{[} does the same as \code{subset}.
#'
#' For replicate-weighted designs, created with \code{svrepdesign} or \code{as.svrepdesign}, \code{[} drops the rows, because functions of the \code{survey} package need it to. The positions of the remaining rows in the full sample are stored in \code{full_index}. Functions that need only the domain, such as \code{\link{svygini}} or \code{\link{svyfgt}} with an absolute threshold, work on the result. Functions that need the whole sample, such as \code{\link{svyfgt}} with a relative threshold, stop with an error: use \code{subset} or \code{\link[survey]{svyby}} instead.
#'
#' @return a survey design object prepared for the functions of the convey package.
#'
#' @author Djalma Pessoa, Anthony Damico, and Guilherme Jacob
#'
#' @seealso \code{\link{convey_prep}}, \code{\link{svyby.convey.design}}
#'
#' @keywords survey
#'
#' @examples
#' library(survey)
#' library(laeken)
#' data(eusilc) ; names( eusilc ) <- tolower( names( eusilc ) )
#'
#' des_eusilc <- svydesign( ids = ~rb030 , strata = ~db040 ,  weights = ~rb050 , data = eusilc )
#' des_eusilc <- convey_prep( des_eusilc )
#'
#' sub_eusilc <- subset( des_eusilc , db040 == "Tyrol" )
#'
#' # all rows are kept
#' nrow( sub_eusilc ) == nrow( des_eusilc )
#'
#' # but only the rows of the domain have weights
#' sum( weights( sub_eusilc ) > 0 )
#'
#' svyarpr( ~ eqincome , sub_eusilc )
#' svymean( ~ eqincome , sub_eusilc )
#'
#' @export
subset.convey.design <- function(x , subset , ...) {
  e <- substitute(subset)

  # database-backed designs only read the variables that they need
  vars <-
    if (inherits(x , "DBIsvydesign"))
      getvars(
        all.vars(e) ,
        x$db$connection ,
        x$db$tablename ,
        updates = x$updates ,
        subset = x$subset
      )
  else
    x$variables

  r <- eval(e , vars , parent.frame())
  r <- rep_len(r & !is.na(r) , length(weights(x , "sampling")))

  x <- zero_weights(x , which(r))

  if (inherits(x , "svyrep.design")) x <- update_degf(x)

  x$call <- sys.call(-1)
  x
}


# degrees of freedom of a replicate-weighted domain, as the survey package does
update_degf <- function(x) {
  if (is.null(x$degf)) {
    rows <- which(weights(x , "sampling") != 0)
    x$degf <-
      survey::degf(structure(
        list(
          repweights = x$repweights[rows , , drop = FALSE] ,
          pweights = x$pweights[rows] ,
          combined.weights = x$combined.weights
        ) ,
        class = "svyrep.design"
      ))
    if (x$degf > length(rows))
      warning("Fewer observations than degrees of freedom in subset")
  }
  x
}


#' @rdname subset.convey.design
#' @export
`[.convey.design` <- function(x , i , j , ... , drop = TRUE) {

  if (inherits(x , "svyrep.design")) {

    # the method of the survey package drops the rows
    y <- x
    class(y) <- setdiff(class(x) , c("convey.design" , "convey.domains"))

    if (missing(i)) {
      y <- y[, j , drop = FALSE]
    } else {
      pos <- row_positions(x , i)
      y$full_index <- x$full_index[pos]
      # database-backed designs have no variables until a function reads them
      if (is.null(y$variables))
        y$variables <- data.frame(row.names = seq_along(x$full_index))
      y <- if (missing(j)) y[pos , ] else y[pos , j]
    }
    class(y) <- setdiff(class(x) , "convey.domains")
    return(y)

  }

  if (!missing(i)) x <- zero_weights(x , row_positions(x , i))
  if (!missing(j) && !is.null(x$variables))
    x$variables <- x$variables[, j , drop = FALSE]
  x
}


# svyby selects each domain with `[`. this internal class makes that selection
# keep every row, in linearized and in replicate-weighted designs.
#' @export
`[.convey.domains` <- function(x , i , j , ... , drop = TRUE) {
  x <- zero_weights(x , row_positions(x , i))
  class(x) <- setdiff(class(x) , "convey.domains")
  x
}


# functions of the survey package keep the behaviour of that package in svyby
is_survey_function <- function(FUN) {
  env <- environment(FUN)
  !is.null(env) && identical(environmentName(topenv(env)) , "survey")
}


# read from the database all the variables that a call needs
load_variables <- function(design , ...) {
  if (!inherits(design , "DBIsvydesign")) return(design)

  vars <- unique(unlist(lapply(Filter(function(z) inherits(z , "formula") , list(...)) , all.vars)))

  # svyby reads them only once, for all domains
  if (identical(design$loaded , length(design$updates)) &&
      all(vars %in% names(design$variables))) return(design)

  design$variables <-
    getvars(
      vars ,
      design$db$connection ,
      design$db$tablename ,
      updates = design$updates ,
      subset = design$subset
    )
  design
}


#' estimates for the domains of a survey design prepared with convey_prep
#'
#' computes estimates on the domains defined by one or more factors. it takes the same arguments as \code{\link[survey]{svyby}} and returns the same kind of object.
#'
#' @param formula a formula specifying the variable to pass to \code{FUN}
#' @param by a formula specifying the factors that define the domains
#' @param design a survey design object prepared with \code{\link{convey_prep}}
#' @param FUN a function of the convey package, a function of the survey package, or any other function that takes a formula and a survey design object as its first two arguments
#' @param ... other arguments to \code{FUN} and to \code{\link[survey]{svyby}}, such as \code{vartype} or \code{keep.names}
#' @param covmat if \code{TRUE}, compute the covariances between the estimates of the domains, for use with \code{\link[survey]{svycontrast}}
#' @param influence if \code{TRUE}, return the influence functions of all domains in the attribute \code{influence}. Only for linearized designs.
#' @param drop.empty.groups if \code{FALSE}, report \code{NA} for empty groups, otherwise drop them from the output
#' @param multicore use the \code{parallel} package to distribute the domains over several processors? Not used with \code{thresh = TRUE}, or if \code{covmat} or \code{influence} is \code{TRUE} in a linearized design.
#'
#' @details
#' Each domain keeps all the rows of the full sample, with weights of zero outside the domain (see \code{\link{subset.convey.design}}). A poverty or richness threshold that is relative to the whole population is therefore the same in all the domains, and its variance is included in the variance of each domain.
#'
#' With \code{covmat = TRUE}, the covariances of linearized designs are computed from the influence functions of the domains, which \code{FUN} must return when called with \code{influence = TRUE}. The covariances of replicate-weighted designs are computed from the replicates, which \code{FUN} must return when called with \code{return.replicates = TRUE}. All the functions of the convey package do it. The covariances include the part that comes from a threshold shared by the domains.
#'
#' With \code{thresh = TRUE}, which \code{\link{svyfgt}}, \code{\link{svyfgtdec}}, \code{\link{svywatts}}, \code{\link{svywattsdec}}, \code{\link{svyrich}} and \code{\link{svyrmpg}} accept, the threshold is in the attribute \code{thresh} of the result, because it is the same in all the domains.
#'
#' If \code{FUN} is a function of the survey package, such as \code{\link[survey]{svymean}}, the result is the one of \code{\link[survey]{svyby}}.
#'
#' @return an object of class \code{svyby}. See \code{\link[survey]{svyby}}.
#'
#' @author Djalma Pessoa, Anthony Damico, and Guilherme Jacob
#'
#' @seealso \code{\link[survey]{svyby}}, \code{\link{convey_prep}}, \code{\link{subset.convey.design}}
#'
#' @keywords survey
#'
#' @examples
#' library(survey)
#' library(laeken)
#' data(eusilc) ; names( eusilc ) <- tolower( names( eusilc ) )
#'
#' des_eusilc <- svydesign( ids = ~rb030 , strata = ~db040 ,  weights = ~rb050 , data = eusilc )
#' des_eusilc <- convey_prep( des_eusilc )
#'
#' # at-risk-of-poverty rate of men and women, with the threshold of the whole population
#' arpr_sex <- svyby( ~ eqincome , ~ rb090 , des_eusilc , svyarpr , covmat = TRUE )
#' arpr_sex
#'
#' # difference between the two rates
#' svycontrast( arpr_sex , c( male = -1 , female = 1 ) )
#'
#' # the threshold used in all the domains
#' gap_sex <-
#'   svyby( ~ eqincome , ~ rb090 , des_eusilc , svyfgt , g = 1 , type_thresh = "relq" , thresh = TRUE )
#' attr( gap_sex , "thresh" )
#'
#' @importFrom survey svyby
#' @export
svyby.convey.design <-
  function(formula ,
           by ,
           design ,
           FUN ,
           ... ,
           covmat = FALSE ,
           influence = covmat ,
           drop.empty.groups = TRUE ,
           multicore = getOption("survey.multicore")) {

    # name of the function, for the result object
    fun.name <- deparse(substitute(FUN))

    # database-backed designs: read all the variables once
    design <- load_variables(design , formula , by , ...)
    if (inherits(design , "DBIsvydesign")) design$loaded <- length(design$updates)

    # functions of the survey package
    if (is_survey_function(FUN)) {
      class(design) <-
        setdiff(class(design) , c("convey.design" , "DBIsvydesign" , "DBIrepdesign"))
      return(
        survey::svyby(
          formula ,
          by ,
          design ,
          FUN ,
          ... ,
          covmat = covmat ,
          drop.empty.groups = drop.empty.groups ,
          multicore = multicore
        )
      )
    }

    is.rep <- inherits(design , "svyrep.design")
    by.influence <- !is.rep && (covmat || influence)

    # keep the threshold that FUN returns with thresh = TRUE, for all the domains. the
    # one that is relative to the full sample is the same in all of them.
    # (the other arguments are not evaluated here, because FUN may not use them)
    wants_thresh <- function(... , thresh = FALSE) isTRUE(thresh)
    by.thresh <- wants_thresh(...)
    thresholds <- list()
    estimate_domain <- FUN
    if (by.thresh) {
      estimate_domain <- function(data , domain , ...) {
        rval <- FUN(data , domain , ...)
        thresh <- attr(rval , "thresh")
        # with return.replicates = TRUE, the estimates are inside a list
        if (is.null(thresh) && is.list(rval)) thresh <- attr(rval[[1]] , "thresh")
        thresholds[[length(thresholds) + 1L]] <<- thresh
        rval
      }
      # the thresholds would be lost in the child processes
      multicore <- FALSE
    }

    # keep the influence functions and the group of each domain
    infs <- list()
    groups <- integer(0)
    domain_function <- estimate_domain
    if (by.influence) {
      byfactor <-
        do.call("interaction" , if (inherits(by , "formula"))
          model.frame(by , design$variables , na.action = na.pass)
          else
            as.data.frame(by))
      domain_function <- function(data , domain , ...) {
        rval <- estimate_domain(data , domain , ... , influence = TRUE)
        inf <- attr(rval , "influence")
        if (is.null(inf)) stop("FUN does not return influence functions")
        infs[[length(infs) + 1L]] <<- as.matrix(inf)
        groups[length(groups) + 1L] <<-
          as.integer(byfactor)[which(weights(domain , "sampling") != 0)[1]]
        rval
      }
      # the influence functions would be lost in the child processes
      multicore <- FALSE
    }

    # the method of the survey package, on domains that keep every row
    by_domains <- utils::getS3method("svyby" , "default" , envir = asNamespace("survey"))
    class(design) <- c("convey.domains" , class(design))
    rval <-
      warn_experimental_once(by_domains(
        formula ,
        by ,
        design ,
        domain_function ,
        ... ,
        covmat = covmat && is.rep ,
        drop.empty.groups = drop.empty.groups ,
        multicore = multicore
      ))

    if (by.influence) {

      # one column per estimate: estimates of the first domain, of the second, ...
      n.stat <- ncol(infs[[1]])
      infs <- do.call(cbind , infs)

      if (covmat) {
        vv <-
          survey::svyrecvar(
            infs ,
            design$cluster ,
            design$strata ,
            design$fpc ,
            postStrata = design$postStrata
          )
        # survey orders the estimates of svyby objects by statistic, then by domain
        n.group <- if (drop.empty.groups) length(groups) else nlevels(byfactor)
        pos <- if (drop.empty.groups) seq_along(groups) else groups
        pos <- as.vector(outer((seq_len(n.stat) - 1L) * n.group , pos , "+"))
        covariances <- matrix(NA_real_ , n.group * n.stat , n.group * n.stat)
        covariances[pos , pos] <- vv
        attr(rval , "var") <- covariances
      }

      if (influence) attr(rval , "influence") <- infs

    }

    if (length(unique(thresholds)) == 1) attr(rval , "thresh") <- thresholds[[1]]

    attr(rval , "svyby")$statistic <- fun.name
    attr(rval , "call") <- sys.call()
    rval
  }
