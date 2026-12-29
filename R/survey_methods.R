# functions of the survey package on designs prepared with convey_prep.
#
# why this file exists
#
#   a convey design keeps every row, and a domain has weights of zero outside it. the
#   functions of convey need this, because a relative poverty threshold comes from the full
#   sample. but some functions of the survey package expect a domain without the other rows:
#   they count rows, or drop the missing values with `[` and assume that the rows are gone.
#   so these functions get a temporary copy of the domain, made by `[` with drop = TRUE (see
#   convey_design.R). the design of the user does not change, and all the computations are
#   the ones of the survey package.
#
# how a function of the survey package gets the copy
#
#   an estimator, in this file, is a function of the survey package with an argument named
#   `design` that is not the first one, such as svymean(x , design). functions that take
#   the design first, such as calibrate(design , ...), change it, and are left as they are.
#
#   1. generic estimators, such as svymean and svyglm, get a method for convey.design.
#
#        .onLoad()                    when convey is loaded
#          survey_estimators()        finds the generic estimators of the installed survey
#          survey_method(generic)     makes the method of each one
#
#        svymean(~y , design)         when the user calls one of them
#          call_survey()              the body of all the methods
#            design[, , drop = TRUE]  the copy of the domain
#            argument_rows()          the same rows of the other arguments
#            survey::svymean()        the result
#
#   2. the other estimators, such as svyhist and svyprcomp, are not generic, so they cannot
#      have a method. they read the design with `$`, `[`, dim, nrow, weights or model.frame.
#      the methods of these functions for convey.design call read_by_estimator(), and give
#      the copy of the domain to an estimator, and the design with every row to any other
#      function.
#
#   svyby has its own method, in convey_design.R, which follows the same steps when FUN is a
#   function of the survey package.
#
# what depends on the survey package
#
#   there is no list of functions here, so new estimators are included without changes in
#   this file. these are the assumptions about the survey package:
#
#   - the estimators have an argument named `design`, after another argument.
#   - the arguments with one value for each row come before `design`, or are objects named
#     in the call, such as in subset = v.
#   - the estimators that are not generic read the design with the functions listed above.
#     design[["variables"]] would have the rows of the full sample.
#
#   to check a new version of the survey package, compare the result of each function on a
#   domain of a design with and without convey_prep, in linearized, calibrated and
#   replicate-weighted designs. the two must be equal.


#' functions of the survey package on designs prepared with convey_prep
#'
#' the functions of the \code{survey} package give the same results on a design prepared with \code{\link{convey_prep}} as on the original design, also in domains.
#'
#' @name convey_and_survey
#'
#' @details
#' A design prepared with \code{\link{convey_prep}} keeps all the rows of the full sample, and a domain has weights of zero outside it (see \code{\link{subset.convey.design}}). The functions of the convey package need these rows for the poverty and richness thresholds that are relative to the whole population. Some functions of the \code{survey} package do not expect them, because they count the rows of the domain.
#'
#' For this reason, the functions of the \code{survey} package that take a formula or a variable and then a design, such as \code{\link[survey]{svymean}}, \code{\link[survey]{svyglm}}, \code{\link[survey]{svyhist}} or \code{\link[survey]{svyby}}, receive a temporary copy of the domain, with the rows that the \code{survey} package would have. The computations are the ones of the installed version of the \code{survey} package, and the design does not change.
#'
#' @section Arguments given as vectors:
#' A variable that is not in the design must have one value for each row of the full sample, also in a domain, because the domain keeps all the rows. The values outside the domain are not used. This is also true for the objects used in a formula or in an argument such as \code{subset}.
#'
#' @section Other functions:
#' Functions that take the design as the first argument, such as \code{\link[survey]{calibrate}} or \code{\link[survey]{withReplicates}}, most functions of other packages, and functions written by the user receive the design with all the rows. The weights outside the domain are zero, so weighted sums are right, but \code{nrow} counts the full sample. To count the rows of the domain, use \code{\link[survey]{unwtd.count}}. If the function must have only the rows of the domain, use \code{design[, , drop = TRUE]}, which returns a design of the \code{survey} package. Weights must be calibrated before \code{\link{convey_prep}}.
#'
#' @section The srvyr package:
#' \code{filter} of the \code{srvyr} package does the same as \code{subset}. In \code{summarise}, \code{n()} and \code{unweighted(n())} count the rows of the domain, and groups without rows in it do not appear. In \code{mutate}, functions such as \code{mean} use all the rows of the full sample, as in \code{update}.
#'
#' A function of convey written for \code{summarise}, as in the vignette \code{"extending-srvyr"}, only receives the incomes of each group. This is enough for the inequality measures and for absolute thresholds. The measures with a threshold relative to the whole population stop with an error. Use \code{\link{svyby.convey.design}} for these.
#'
#' @author Djalma Pessoa, Anthony Damico, and Guilherme Jacob
#'
#' @seealso \code{\link{convey_prep}}, \code{\link{subset.convey.design}}, \code{\link{svyby.convey.design}}
#'
#' @keywords survey
#'
#' @examplesIf requireNamespace("laeken", quietly = TRUE)
#' library(survey)
#' library(laeken)
#' data(eusilc) ; names( eusilc ) <- tolower( names( eusilc ) )
#'
#' des_eusilc <- svydesign( ids = ~rb030 , strata = ~db040 ,  weights = ~rb050 , data = eusilc )
#' con_eusilc <- convey_prep( des_eusilc )
#'
#' # the same domain, without and with convey_prep
#' sub_des <- subset( des_eusilc , age > 60 )
#' sub_con <- subset( con_eusilc , age > 60 )
#'
#' svymean( ~ eqincome , sub_des )
#' svymean( ~ eqincome , sub_con )
#'
#' # a vector has one value for each row of the full sample
#' income_thousands <- eusilc$eqincome / 1000
#' svymean( ~ income_thousands , sub_con )
#'
#' # a function written by the user receives all the rows
#' count_rows <- function( design ) nrow( design )
#' count_rows( sub_con )
#'
#' # unless the domain is given as a design of the survey package
#' count_rows( sub_con[, , drop = TRUE ] )
NULL


# the rows of the domain in an argument with one value for each row of the full sample.
#
# x          the argument: a vector, matrix, data frame, list of these, or formula. in a
#            formula, the objects that are not variables of the design are the ones changed
# rows       the positions of the rows of the domain, or NULL to change nothing
# n          the number of rows of the full sample. an argument of any other size stays as
#            it is, and the survey package checks it
# variables  the names of the variables of the design
argument_rows <- function(x , rows , n , variables = NULL) {
  if (is.null(rows)) return(x)

  if (inherits(x , "formula")) {
    env <- environment(x)
    if (is.null(env)) return(x)
    environment(x) <- object_rows(setdiff(all.vars(x) , variables) , env , rows , n)
    return(x)
  }

  if (is.data.frame(x) || is.matrix(x)) {
    if (nrow(x) == n) x <- x[rows , , drop = FALSE]
  } else if (is.atomic(x) && !is.null(x)) {
    if (length(x) == n) x <- x[rows]
  } else if (identical(class(x) , "list")) {
    x[] <- lapply(x , argument_rows , rows = rows , n = n , variables = variables)
  }
  x
}


# an environment where the objects with one value for each row only have the rows of the
# domain. the objects of the user, in `env`, do not change: the new ones hide them.
#
# objects    the names of the objects to look for
# env        the environment where they are
# rows , n   as in argument_rows
object_rows <- function(objects , env , rows , n) {
  new <- new.env(parent = env)
  for (v in objects) {
    x <- get0(v , envir = env)
    if (is.data.frame(x) || is.atomic(x)) {
      y <- argument_rows(x , rows , n)
      if (NROW(y) != NROW(x)) assign(v , y , envir = new)
    }
  }
  if (length(ls(new , all.names = TRUE)) == 0) env else new
}


# call an estimator of the survey package again, with the copy of the domain. this is what
# all the methods made by survey_method() do.
#
# it evaluates the call of the user again, instead of calling the function with the values
# of the arguments, because some estimators, such as svyglm, do not evaluate all of their
# arguments in the usual way.
#
# generic    the name of the estimator, such as "svymean"
# cl         the call of the user, from match.call()
# frame      the environment of the method, where its arguments are
# caller     the environment where the user called the estimator
call_survey <- function(generic , cl , frame , caller) {
  design <- get("design" , envir = frame)
  n <- length(weights(design , "sampling"))
  domain <- design[, , drop = TRUE]
  # some designs keep all the rows also in the survey package
  rows <- if (length(weights(domain , "sampling")) < n) which(!design$outside)
  variables <- names(design$variables)

  # the arguments before `design` in the estimator that are in the call
  args <- names(cl)[-1]
  first <- names(formals(getExportedValue("survey" , generic)))
  first <- intersect(first[seq_len(match("design" , first) - 1)] , args)

  # a formula written in the call stays as it is, because some estimators evaluate it with
  # the variables of the design
  is_formula <- function(x) is.call(x) && identical(x[[1]] , as.name("~"))
  first <- first[!vapply(as.list(cl)[first] , is_formula , NA)]

  # these formulas and arguments such as `subset` are evaluated in the environment `env`,
  # so the objects that they use must have the rows of the domain there. names such as ..1
  # are the arguments of a function that called the estimator with `...`
  others <- unlist(lapply(as.list(cl)[-1][!(args %in% c(first , "design"))] , all.vars))
  others <- grep("^\\.\\.[0-9]+$" , setdiff(others , variables) , value = TRUE , invert = TRUE)
  env <-
    new.env(parent = if (is.null(rows)) caller else object_rows(others , caller , rows , n))

  # the new call: the function of the survey package, the arguments with the rows of the
  # domain, and the copy of the domain
  new.cl <- cl
  new.cl[[1]] <- call("::" , quote(survey) , as.name(generic))
  for (a in first) {
    x <- argument_rows(get(a , envir = frame) , rows , n , variables)
    if (inherits(x , "formula")) {
      new.cl[[a]] <- x
    } else {
      assign(paste0(".convey_" , a) , x , envir = env)
      new.cl[[a]] <- as.name(paste0(".convey_" , a))
    }
  }
  assign(".convey_design" , domain , envir = env)
  new.cl$design <- quote(.convey_design)

  rval <- eval(new.cl , env)

  # the result shows the call of the user
  if (is.list(rval) && is.call(rval[["call"]])) {
    cl[[1]] <- as.name(generic)
    rval[["call"]] <- cl
  }
  rval
}


# the names of the generic estimators of the installed version of the survey package. a
# function is generic, here, if the survey package has a method of it for its own designs.
survey_estimators <- function() {
  ns <- asNamespace("survey")
  has_method <- function(f)
    any(vapply(
      c("survey.design" , "survey.design2" , "svyrep.design" , "default") ,
      function(cl) !is.null(utils::getS3method(f , cl , optional = TRUE , envir = ns)) ,
      NA
    ))
  is_estimator <- function(f) {
    x <- get(f , envir = ns)
    if (!is.function(x) || is.primitive(x)) return(FALSE)
    position <- match("design" , names(formals(x)))
    !is.na(position) && position > 1 && has_method(f)
  }
  Filter(is_estimator , getNamespaceExports("survey"))
}


# the method of one estimator for convey.design. it has the arguments of the generic, and
# only calls call_survey().
survey_method <- function(generic) {
  method <- function() NULL
  formals(method) <- formals(getExportedValue("survey" , generic))
  body(method) <-
    bquote(call_survey(.(generic) , match.call() , environment() , parent.frame()))
  environment(method) <- topenv()
  method
}


# is an estimator of the survey package reading the design?
#
# this is for the estimators that are not generic. it is only called by the methods below
# and by `[.convey.design`, and looks at the function that called the method. that function
# is an estimator if it belongs to the survey package and has an argument named `design`
# that is not the first one.
#
# x          the design
read_by_estimator <- function(x) {
  # svyby.convey.design needs all the rows
  if (inherits(x , "convey.domains")) return(FALSE)
  frame <- sys.parent(2)
  if (frame == 0) return(FALSE)
  f <- sys.function(frame)
  # nrow( design ) calls dim( design )
  if (identical(f , base::nrow)) {
    frame <- sys.parents()[frame]
    if (frame == 0) return(FALSE)
    f <- sys.function(frame)
  }
  position <- match("design" , names(formals(f)))
  !is.na(position) && position > 1 && identical(topenv(environment(f)) , asNamespace("survey"))
}

# the methods that give the copy of the domain to these estimators. any other function gets
# the design with every row.

#' @export
`$.convey.design` <- function(x , name) {
  if (read_by_estimator(x)) x <- x[, , drop = TRUE]
  x <- unclass(x)
  # see srvyr_methods.R
  if (name == "variables" && any(x$outside) && read_by_srvyr_groups(sys.parent()))
    return(srvyr_groups(x$variables , x$outside))
  x[[name , exact = FALSE]]
}

#' @export
dim.convey.design <- function(x) {
  if (read_by_estimator(x)) dim(x[, , drop = TRUE]) else NextMethod()
}

#' @importFrom stats weights
#' @export
weights.convey.design <- function(object , ...) {
  if (read_by_estimator(object)) weights(object[, , drop = TRUE] , ...) else NextMethod()
}

#' @importFrom stats model.frame
#' @export
model.frame.convey.design <- function(formula , ...) {
  if (read_by_estimator(formula)) model.frame(formula[, , drop = TRUE] , ...) else NextMethod()
}


# register the methods of the generic estimators when convey is loaded. they are made here,
# and not when convey is installed, so that they are the ones of the version of the survey
# package in use.
.onLoad <- function(libname , pkgname) {
  ns <- asNamespace("survey")
  for (f in survey_estimators())
    # svyby has its own method
    if (is.null(utils::getS3method(f , "convey.design" , optional = TRUE , envir = ns)) && f != "svyby")
      registerS3method(f , "convey.design" , survey_method(f) , envir = ns)

  # only if srvyr is in use, now or later in the session (see srvyr_methods.R)
  if (isNamespaceLoaded("srvyr")) register_srvyr()
  setHook(packageEvent("srvyr" , "onLoad") , register_srvyr)
}
