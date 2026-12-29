#' dimensions of a multidimensional poverty measure
#'
#' Creates the object that the multidimensional measures use: the dimensions, the threshold of each one, their weights and, optionally, their blocks and the poverty cutoff.
#'
#' @param dimensions a named list with one element for each dimension. The names are the variables of the design, and each element says who is deprived (see the section \emph{Thresholds}).
#' @param weights positive numbers: one for each dimension or, with \code{blocks}, one for each block. The names tell which. Without names, there must be one for each dimension, in the order of the list. They do not have to add up to 1. By default, each dimension weighs 1 or, with \code{blocks}, each block weighs 1, split equally among its dimensions.
#' @param blocks optional groups of dimensions, used to set weights and to report results: a list with the dimensions of each block, such as \code{list(money = "income", housing = c("nowater", "water"))}. It can also be a character vector with the block of each dimension, with the dimensions as names, such as \code{c(income = "money", nowater = "housing", water = "housing")}. Without names, the vector follows the order of the dimensions. Every dimension must be in one block, and only in one.
#' @param k the poverty cutoff, in the same unit as the weights: a person is poor if the weights of the dimensions in which they are deprived add up to \code{k} or more. With \code{k = 0}, a person is poor if deprived in at least one dimension. \code{NA}, the default, means that it is not set. It can also be given to \code{\link{svyafc}}.
#' @param na.rm what to do with people with a missing dimension: \code{"keep"}, the same as \code{FALSE} and the default, leaves them in, and the result is \code{NA}; \code{"omit"}, the same as \code{TRUE}, leaves them out; \code{"not deprived"} takes a missing dimension as no deprivation. It can also be given to \code{\link{svyafc}}.
#' @param x,object an object created by \code{multidimensional}
#' @param n the number of dimensions to print
#' @param by \code{"dimension"} for the weight of each dimension, or \code{"block"} for the one of each block
#' @param i the dimensions to keep or, if negative, to drop
#' @param ... in \code{update}, the parts to change: dimensions, by name, or \code{weights}, \code{blocks}, \code{k} and \code{na.rm}. Not used in the other methods.
#'
#' @section Thresholds:
#' The element of each dimension depends on the kind of variable:
#' \describe{
#' \item{numeric}{a number, or a formula with a variable of the design that has the threshold of each person, such as \code{~ z}. People below the threshold are deprived.}
#' \item{numeric, with options}{a list with \code{type_thresh}, \code{abs_thresh}, \code{percent}, \code{quantiles} and \code{strict}, as in \code{\link{svyfgt}}. With \code{type_thresh = "relq"}, the threshold is \code{percent} (0.6 by default) times the quantile \code{quantiles} (the median by default). With \code{"relm"}, it is \code{percent} times the mean. With \code{"abs"}, it is \code{abs_thresh}.}
#' \item{ordered factor}{the name of a level. People in the levels below it are deprived, so the levels must go from worst to best.}
#' \item{logical or 0/1}{the value that means deprivation, \code{TRUE} or \code{FALSE}.}
#' \item{factor or text}{\code{list(deprived = )}, with the categories that mean deprivation.}
#' \item{none}{\code{NA}, for a dimension without a threshold. \code{\link{svyafc}} does not accept it.}
#' }
#'
#' Relative thresholds are estimated from the full sample when a measure is computed, also if the design is a domain.
#'
#' In numeric dimensions, people exactly at the threshold are not deprived, as in Alkire and Foster (2011). This is different from \code{\link{svyfgt}}, which counts them as poor by default. To count them, use \code{strict = FALSE} in the list of the dimension.
#'
#' Relative thresholds and \code{strict = FALSE} are experimental: \code{\link{svyafc}} and \code{\link{svyafcdec}} give a warning, because they were not matched with a published result.
#'
#' @section Choice of k:
#' Which deprivations make a person poor is a normative choice. With weights of 1, \code{k = 2} means at least two dimensions. With blocks, \code{k} counts blocks: with three blocks, \code{k = 1} is one third of the total weight, the cutoff of the global Multidimensional Poverty Index (Alkire and others, 2015, section 5.6). To count dimensions and keep the blocks in the reports, give each dimension a weight of 1, such as in \code{update(md, weights = rep(1, length(md)), k = 2)}. The index then uses these weights too, because the same weights decide who is poor and measure the intensity (section 5.2.3). \code{\link{summary.multidimensional}} shows who is poor with each value.
#'
#' @return an object of class \code{multidimensional}: a list with the dimensions, with their weights, blocks, \code{k} and \code{na.rm} in attributes. \code{names} and \code{length} work as in a list. \code{print} shows one line for each dimension, and \code{as.data.frame} returns the same table. \code{update} changes a part of the object and checks it again. \code{[} keeps some dimensions, with the weights that they have. \code{weights} returns the weights, and \code{formula} the formula with the dimensions, for \code{\link{svyby.convey.design}}.
#'
#' @author Guilherme Jacob, Djalma Pessoa, and Anthony Damico
#'
#' @seealso \code{\link{svyafc}}, \code{\link{svyafcdec}}, \code{\link{summary.multidimensional}}
#'
#' @references Sabina Alkire and James Foster (2011). Counting and multidimensional poverty measurement.
#' \emph{Journal of Public Economics}, Vol. 95, No. 7-8, pp. 476-487. DOI \doi{10.1016/j.jpubeco.2010.11.006}
#'
#' Sabina Alkire, James Foster, Suman Seth, Maria Emma Santos, Jose Manuel Roche and Paola Ballon (2015).
#' \emph{Multidimensional Poverty Measurement and Analysis}. Oxford: Oxford University Press.
#'
#' @keywords survey
#'
#' @examples
#' md <-
#'   multidimensional(
#'     list(
#'       income = list( type_thresh = "relq" , percent = .6 , quantiles = .5 ) ,
#'       school = "primary" ,
#'       nowater = TRUE ,
#'       water = list( deprived = c( "well" , "river" ) )
#'     ) ,
#'     blocks =
#'       list( money = "income" , education = "school" , housing = c( "nowater" , "water" ) ) ,
#'     k = 1
#'   )
#' md
#'
#' weights( md )
#' weights( md , by = "block" )
#' formula( md )
#'
#' # another threshold, and other weights
#' update( md , income = 500 , weights = c( money = 2 , education = 1 , housing = 1 ) )
#'
#' # poor if deprived in at least two dimensions, whatever their blocks
#' update( md , weights = rep( 1 , length( md ) ) , k = 2 )
#'
#' # without the first dimension
#' md[ -1 ]
#'
#' @export
multidimensional <- function(dimensions , weights = NULL , blocks = NULL , k = NA , na.rm = "keep") {
  if (!is.list(dimensions) || is.data.frame(dimensions) || length(dimensions) == 0)
    stop("dimensions= must be a named list with one element for each dimension, such as list( income = 500 , school = \"primary\" ).")
  labels <- names(dimensions)
  if (is.null(labels) || anyNA(labels) || any(labels == ""))
    stop("all the elements of dimensions= must have the name of a variable.")
  if (anyDuplicated(labels))
    stop("these dimensions are repeated: " , quoted(unique(labels[duplicated(labels)])) , ".")
  reserved <- intersect(labels , c("weights" , "blocks" , "k" , "na.rm" , "object"))
  if (length(reserved) > 0)
    stop("these names cannot be used for dimensions, because they are arguments: " , quoted(reserved) , ". rename the variables.")

  # one error for all the dimensions
  specs <- problems <- list()
  for (v in labels) {
    spec <- dimension_threshold(dimensions[[v]])
    if (is.character(spec)) problems[[v]] <- spec else specs[[v]] <- spec
  }
  stop_problems(problems)

  # the user can give the blocks and the weights in any order
  blocks <- dimension_blocks(blocks , labels)
  final <- dimension_weights(weights , blocks , labels)

  structure(
    specs ,
    weights = final ,
    blocks = blocks ,
    k = check_k(k , final , one = TRUE) ,
    na.rm = check_na(na.rm) ,
    # as given, so that update() can compute them again
    given = weights ,
    class = "multidimensional"
  )
}


### arguments of the object -----------------------------------------------------

quoted <- function(x) paste0("`" , x , "`" , collapse = ", ")

# one error with all the variables that have problems
stop_problems <- function(problems) {
  if (length(problems) > 0)
    stop(
      paste0("`" , names(problems) , "`: " , unlist(problems) , collapse = "; ") , "." ,
      call. = FALSE
    )
}

# what the user wrote for one dimension, as a list with its `type`. returns a text if there
# is a problem.
dimension_threshold <- function(x) {
  one <- is.atomic(x) && length(x) == 1

  if (one && is.na(x)) return(list(type = "none"))
  if (inherits(x , "formula")) return(absolute_dimension(x))
  if (is.numeric(x)) {
    if (!one) return("must have one threshold. for one threshold for each person, use a formula, such as ~ z")
    return(absolute_dimension(x))
  }
  if (is.logical(x) && one) return(list(type = "logical" , value = as.vector(x)))
  if (is.character(x) || is.factor(x)) {
    if (!one) return("must have the name of one level. to list categories, use list( deprived = )")
    return(list(type = "ordered" , level = as.character(x)))
  }
  if (!is.list(x) || is.null(names(x)) || any(names(x) == ""))
    return("the threshold must be a number, a formula, a level, TRUE, FALSE, NA, or a list with names")

  if ("deprived" %in% names(x)) {
    if (length(x) > 1) return("a list with `deprived` cannot have other elements")
    if (!is.atomic(x$deprived) && !is.factor(x$deprived) || length(x$deprived) == 0 || anyNA(x$deprived))
      return("`deprived` must have the names of one or more categories")
    return(list(type = "categories" , deprived = unique(as.character(x$deprived))))
  }

  unknown <- setdiff(names(x) , c("type_thresh" , "abs_thresh" , "percent" , "quantiles" , "strict"))
  if (length(unknown) > 0) return(paste("the list has unknown elements:" , quoted(unknown)))
  strict <- if (is.null(x$strict)) TRUE else x$strict
  if (!isTRUE(strict) && !isFALSE(strict)) return("`strict` must be TRUE or FALSE")
  type <- x$type_thresh
  if (is.null(type) && !is.null(x$abs_thresh)) type <- "abs"
  if (!is.character(type) || length(type) != 1 || !(type %in% c("abs" , "relq" , "relm")))
    return('`type_thresh` must be "relq", "relm" or "abs"')

  if (type == "abs") {
    if (!is.null(x$percent) || !is.null(x$quantiles))
      return('`percent` and `quantiles` are only for `type_thresh` "relq" or "relm"')
    if (is.null(x$abs_thresh)) return('`abs_thresh` is needed with `type_thresh` "abs"')
    return(absolute_dimension(x$abs_thresh , strict))
  }

  if (!is.null(x$abs_thresh)) return('`abs_thresh` is only for `type_thresh` "abs"')
  if (type == "relm" && !is.null(x$quantiles)) return('`quantiles` is only for `type_thresh` "relq"')
  percent <- if (is.null(x$percent)) 0.6 else x$percent
  quantiles <- if (is.null(x$quantiles)) 0.5 else x$quantiles
  if (!is_number(percent) || percent <= 0) return("`percent` must be a positive number")
  if (!is_number(quantiles) || quantiles <= 0 || quantiles >= 1) return("`quantiles` must be a number between 0 and 1")
  list(type = "relative" , type_thresh = type , percent = percent , quantiles = quantiles , strict = strict)
}

is_number <- function(x) is.numeric(x) && length(x) == 1 && is.finite(x)

absolute_dimension <- function(x , strict = TRUE) {
  if (inherits(x , "formula")) {
    if (length(x) != 2 || !is.name(x[[2]])) return("the formula of the threshold must have the name of one variable, such as ~ z")
  } else if (!is_number(x))
    return("the threshold must be one finite number, or a formula with a variable of the design")
  list(type = "absolute" , thresh = x , strict = strict)
}

is_relative <- function(md) vapply(unclass(md) , function(s) s$type == "relative" , NA)

# the block of each dimension, in the order of the dimensions. a list has the dimensions of each block
dimension_blocks <- function(blocks , labels) {
  if (is.null(blocks)) return(NULL)
  if (is.list(blocks)) {
    if (is.null(names(blocks)) || anyNA(names(blocks)) || any(names(blocks) == ""))
      stop("all the elements of blocks= must have the name of a block, such as list( housing = c( \"water\" , \"sewage\" ) )." , call. = FALSE)
    if (anyDuplicated(names(blocks)))
      stop("these blocks are repeated: " , quoted(unique(names(blocks)[duplicated(names(blocks))])) , "." , call. = FALSE)
    if (!all(vapply(blocks , function(b) is.character(b) && length(b) > 0 && !anyNA(b) , NA)))
      stop("each block of blocks= must have the names of one or more dimensions." , call. = FALSE)
    blocks <- stats::setNames(rep(names(blocks) , lengths(blocks)) , unlist(blocks , use.names = FALSE))
  } else {
    # c( housing = c( "water" , "sewage" ) ) loses the names of the blocks
    if (!is.null(names(blocks)) && !any(names(blocks) %in% labels) && all(blocks %in% labels))
      stop("to give the dimensions of each block, use a list in blocks=, such as list( housing = c( \"water\" , \"sewage\" ) )." , call. = FALSE)
    blocks <- stats::setNames(as.character(blocks) , names(blocks))
  }
  if (is.null(names(blocks))) {
    if (length(blocks) != length(labels))
      stop("blocks= must have one block for each dimension." , call. = FALSE)
    names(blocks) <- labels
  }
  # every dimension must be in one block, and only in one
  given <- names(blocks)
  problems <-
    list(
      "these dimensions are not in any block: " = setdiff(labels , given) ,
      "these dimensions are in blocks= more than once: " = unique(given[duplicated(given)]) ,
      "blocks= has names that are not dimensions: " = setdiff(given , labels)
    )
  problems <- problems[lengths(problems) > 0]
  if (length(problems) > 0)
    stop(paste0(names(problems) , vapply(problems , quoted , "") , "." , collapse = " ") , call. = FALSE)
  if (anyNA(blocks) || any(blocks == "")) stop("blocks= cannot have missing or empty names." , call. = FALSE)
  blocks[labels]
}

# the names of an argument must be the ones of the dimensions (or blocks), once each
check_names <- function(x , labels , argument) {
  wrong <- c(setdiff(x , labels) , setdiff(labels , x) , x[duplicated(x)])
  if (length(wrong) > 0)
    stop(argument , "= must have each dimension once. check " , quoted(unique(wrong)) , "." , call. = FALSE)
}

# the final weight of each dimension
dimension_weights <- function(weights , blocks , labels) {
  d <- length(labels)
  split_blocks <- function(x) stats::setNames(x[blocks] / as.vector(table(blocks)[blocks]) , labels)

  if (is.null(weights)) {
    if (is.null(blocks)) return(stats::setNames(rep(1 , d) , labels))
    return(split_blocks(stats::setNames(rep(1 , length(unique(blocks))) , unique(blocks))))
  }

  if (!is.numeric(weights) || !all(is.finite(weights)) || any(weights <= 0))
    stop("weights= must have positive numbers." , call. = FALSE)

  given <- names(weights)
  if (is.null(given)) {
    if (length(weights) != d)
      stop(
        "weights= must have one number for each of the " , d , " dimensions" ,
        if (!is.null(blocks)) ". to give the weights of the blocks, use their names" , "." ,
        call. = FALSE
      )
    return(stats::setNames(as.vector(weights) , labels))
  }

  weights <- stats::setNames(as.vector(weights) , given)
  if (!is.null(blocks) && !setequal(given , labels) && any(given %in% blocks)) {
    if (any(given %in% setdiff(labels , blocks)))
      stop("the names of weights= must be either dimensions or blocks, not both." , call. = FALSE)
    wrong <- c(setdiff(given , blocks) , setdiff(blocks , given) , given[duplicated(given)])
    if (length(wrong) > 0)
      stop("weights= must have each block once. check " , quoted(unique(wrong)) , "." , call. = FALSE)
    return(split_blocks(weights))
  }
  check_names(given , labels , "weights")
  weights[labels]
}

# sums of weights, such as three times 1/3, have rounding errors
count_tolerance <- function(total) 1e-9 * total

check_k <- function(k , weights , one = FALSE) {
  if (length(k) == 0 || (one && length(k) != 1) || !(is.numeric(k) || all(is.na(k))))
    stop("k= must be " , if (one) "one number" else "one or more numbers" , ", or NA." , call. = FALSE)
  if (length(k) == 1 && is.na(k)) return(NA_real_)
  total <- sum(weights)
  if (anyNA(k)) stop("k= cannot have missing values together with numbers." , call. = FALSE)
  value <- function(x) paste(sprintf("%.7g" , x) , collapse = ", ")
  above <- k > total + count_tolerance(total)
  if (any(k < 0 | above))
    stop(
      if (any(above)) paste0("k = " , value(k[above]) , " is above " , value(total) , ", the total of the weights. ")
      else paste0("k = " , value(k[k < 0]) , " is below 0. ") ,
      "k= is in the same unit as the weights: use " , if (one) "a number" else "numbers" , " between 0 and " , value(total) , "." ,
      call. = FALSE
    )
  as.vector(k)
}

check_na <- function(na.rm) {
  if (isTRUE(na.rm)) return("omit")
  if (isFALSE(na.rm)) return("keep")
  if (!is.character(na.rm) || length(na.rm) != 1 || !(na.rm %in% c("keep" , "omit" , "not deprived")))
    stop('na.rm= must be "keep" (or FALSE), "omit" (or TRUE) or "not deprived".' , call. = FALSE)
  na.rm
}

# numbers in the text of messages and tables
number <- function(x , digits = 4) vapply(x , function(z) format(signif(z , digits) , scientific = FALSE , trim = TRUE) , "")
# a share that is not zero or one is never shown as 0% or 100%, but as <0.1% or >99.9%
share <- function(x , digits = 0) {
  if (length(x) == 0) return(character(0))
  text <- paste0(formatC(100 * x , format = "f" , digits = digits) , "%")
  unit <- 10 ^ -digits
  end <- function(z) paste0(formatC(z , format = "f" , digits = digits) , "%")
  # the tolerance is for sums that are zero or one except for rounding errors
  small <- !is.na(x) & x > 1e-12 & text == end(0)
  large <- !is.na(x) & x < 1 - 1e-12 & text == end(100)
  text[small] <- paste0("<" , end(unit))
  text[large] <- paste0(">" , end(100 - unit))
  text[is.na(x)] <- "NA"
  text
}

# who is poor, in words
poor_rule <- function(k , weights) {
  d <- length(weights)
  if (k == 0) return("deprived in at least one dimension")
  if (all(weights == 1)) return(paste("at least" , number(k) , "of" , d))
  paste0("at least " , number(k) , " of " , number(sum(weights)) , ", " , share(k / sum(weights)) , " of the total weight")
}


### methods -----------------------------------------------------------------------

# what counts as deprived in one dimension, in words. `value` is the estimated threshold
deprived_text <- function(spec) {
  sign <- if (isFALSE(spec$strict)) "<=" else "<"
  switch(
    spec$type ,
    none = "no threshold" ,
    absolute = paste(sign , if (inherits(spec$thresh , "formula")) as.character(spec$thresh[[2]]) else number(spec$thresh , 7)) ,
    relative = paste(
      sign , share_text(spec$percent) , "of the" ,
      if (spec$type_thresh == "relm") "mean"
      else if (spec$quantiles == 0.5) "median"
      else paste("quantile" , number(spec$quantiles))
    ) ,
    ordered = paste("below" , dQuote(spec$level , FALSE)) ,
    logical = as.character(spec$value) ,
    categories = paste(dQuote(spec$deprived , FALSE) , collapse = ", ")
  )
}
share_text <- function(x) paste0(number(100 * x) , "%")

#' @rdname multidimensional
#' @export
as.data.frame.multidimensional <- function(x , ...) {
  w <- attr(x , "weights")
  blocks <- attr(x , "blocks")
  specs <- unclass(x)
  rval <- data.frame(dimension = names(x) , stringsAsFactors = FALSE)
  if (!is.null(blocks)) rval$block <- unname(blocks)
  rval$deprived <- unname(vapply(specs , deprived_text , ""))
  rval$type <- unname(vapply(specs , function(s) s$type , ""))
  rval$weight <- unname(w)
  rval$share <- unname(w / sum(w))
  rval
}

#' @rdname multidimensional
#' @export
print.multidimensional <- function(x , n = 20 , ...) {
  blocks <- attr(x , "blocks")
  w <- attr(x , "weights")
  cat(
    "Multidimensional object: " , length(x) , if (length(x) == 1) " dimension" else " dimensions" ,
    if (!is.null(blocks)) paste0(" in " , length(unique(blocks)) , if (length(unique(blocks)) == 1) " block" else " blocks") ,
    "\n\n" , sep = ""
  )
  tab <- as.data.frame(x)
  short <- nchar(tab$deprived) > 40
  tab$deprived[short] <- paste0(substr(tab$deprived[short] , 1 , 37) , "...")
  print_dimensions(
    tab ,
    list("deprived if" = tab$deprived , type = tab$type) ,
    n
  )
  k <- attr(x , "k")
  cat("\npoor: " , if (is.na(k)) "k is not set" else poor_rule(k , w) , "\n" , sep = "")
  cat("k goes from 0 to " , number(sum(w)) , ", the total of the weights\n" , sep = "")
  cat(
    "missing values: " ,
    switch(
      attr(x , "na.rm") ,
      keep = '"keep", nothing is removed' ,
      omit = '"omit", people with a missing dimension are left out' ,
      `not deprived` = '"not deprived", a missing dimension counts as no deprivation'
    ) , "\n" , sep = ""
  )
  invisible(x)
}

# table with one line for each dimension, under the line of its block. `columns` are texts,
# between the names and the weights.
print_dimensions <- function(tab , columns , n = 20) {
  weight <- formatC(tab$weight , format = "f" , digits = weight_digits(tab$weight))
  body <- c(list(dimension = tab$dimension) , columns , list(weight = weight , share = share(tab$share , 1)))
  body <- as.data.frame(body , optional = TRUE , stringsAsFactors = FALSE)
  shown <- seq_len(nrow(tab))
  if (!is.null(tab$block)) shown <- order(match(tab$block , unique(tab$block)))
  left <- max(0 , length(shown) - n)
  shown <- shown[seq_len(length(shown) - left)]

  lines <- list()
  empty <- stats::setNames(as.list(rep("" , ncol(body))) , names(body))
  last <- NULL
  for (i in shown) {
    if (!is.null(tab$block) && !identical(tab$block[i] , last)) {
      last <- tab$block[i]
      these <- tab$block == last
      header <- empty
      header$dimension <- last
      header$weight <- formatC(sum(tab$weight[these]) , format = "f" , digits = weight_digits(tab$weight))
      header$share <- share(sum(tab$share[these]) , 1)
      lines[[length(lines) + 1]] <- header
    }
    line <- as.list(body[i , ])
    if (!is.null(tab$block)) line$dimension <- paste0("  " , line$dimension)
    lines[[length(lines) + 1]] <- line
  }
  if (left == 0) {
    total <- empty
    total$dimension <- "total"
    total$weight <- formatC(sum(tab$weight) , format = "f" , digits = weight_digits(tab$weight))
    total$share <- share(1 , 1)
    lines[[length(lines) + 1]] <- total
  }
  cells <- vapply(names(body) , function(v) c(v , vapply(lines , function(l) l[[v]] , "")) , character(length(lines) + 1))
  right <- setdiff(colnames(cells) , c("dimension" , "deprived if" , "type"))
  for (v in colnames(cells)) cells[, v] <- format(cells[, v] , justify = if (v %in% right) "right" else "left")
  cat(paste0(" " , apply(cells , 1 , paste , collapse = "  ")) , sep = "\n")
  if (left > 0) cat(" ... and" , left , "more dimensions (use n = to show them)\n")
}

weight_digits <- function(w) if (all(abs(w * 10 - round(w * 10)) < 1e-8)) 1 else 3

#' @rdname multidimensional
#' @export
update.multidimensional <- function(object , ...) {
  changes <- list(...)
  if (length(changes) == 0) return(object)
  if (is.null(names(changes)) || any(names(changes) == ""))
    stop("all the changes must have names, such as update( md , k = 2 ).")
  arguments <- c("weights" , "blocks" , "k" , "na.rm")
  unknown <- setdiff(names(changes) , c(names(object) , arguments))
  if (length(unknown) > 0)
    stop("the object does not have these dimensions: " , quoted(unknown) , ". to add dimensions, use multidimensional().")

  dimensions <- lapply(unclass(object) , threshold_argument)
  attributes(dimensions) <- list(names = names(object))
  args <-
    list(
      weights = attr(object , "given") ,
      blocks = attr(object , "blocks") ,
      k = attr(object , "k") ,
      na.rm = attr(object , "na.rm")
    )
  for (v in names(changes)) {
    if (v %in% arguments) args[v] <- changes[v]
    else if (is.null(changes[[v]])) stop("to drop a dimension, use [ , such as md[ -1 ].")
    else dimensions[[v]] <- changes[[v]]
  }
  do.call(multidimensional , c(list(dimensions) , args))
}

# the inverse of dimension_threshold
threshold_argument <- function(spec)
  switch(
    spec$type ,
    none = NA ,
    absolute = list(type_thresh = "abs" , abs_thresh = spec$thresh , strict = spec$strict) ,
    relative = c(
      list(type_thresh = spec$type_thresh , percent = spec$percent , strict = spec$strict) ,
      if (spec$type_thresh == "relq") list(quantiles = spec$quantiles)
    ) ,
    ordered = spec$level ,
    logical = spec$value ,
    categories = list(deprived = spec$deprived)
  )

#' @rdname multidimensional
#' @export
`[.multidimensional` <- function(x , i) {
  labels <- names(x)
  if (missing(i)) return(x)
  unknown <- if (is.character(i)) setdiff(i , labels) else character(0)
  if (length(unknown) > 0) stop("the object does not have these dimensions: " , quoted(unknown) , ".")
  keep <- stats::setNames(seq_along(labels) , labels)[i]
  if (length(keep) == 0 || anyNA(keep)) stop("select at least one dimension of the object, and only dimensions that it has.")

  w <- attr(x , "weights")[keep]
  k <- attr(x , "k")
  if (!is.na(k) && k > sum(w) + count_tolerance(sum(w)))
    stop("k = " , number(k) , " is above " , number(sum(w)) , ", the total weight of these dimensions. change it first, such as in update( md , k = NA ).")
  dimensions <- lapply(unclass(x)[keep] , threshold_argument)
  blocks <- attr(x , "blocks")
  multidimensional(dimensions , weights = w , blocks = if (!is.null(blocks)) blocks[keep] , k = k , na.rm = attr(x , "na.rm"))
}

#' @rdname multidimensional
#' @export
weights.multidimensional <- function(object , by = c("dimension" , "block") , ...) {
  by <- match.arg(by)
  w <- attr(object , "weights")
  if (by == "dimension") return(w)
  blocks <- attr(object , "blocks")
  if (is.null(blocks)) stop("this object has no blocks. see blocks= in ?multidimensional.")
  vapply(split(w , factor(blocks , unique(blocks))) , sum , 0)
}

#' @rdname multidimensional
#' @export
formula.multidimensional <- function(x , ...) {
  terms <- lapply(names(x) , as.name)
  stats::as.formula(call("~" , Reduce(function(a , b) call("+" , a , b) , terms)) , env = globalenv())
}


### check against the design ------------------------------------------------------

# variables with the thresholds of each person, for load_variables()
threshold_formulas <- function(md) {
  f <- lapply(unclass(md) , function(s) if (inherits(s$thresh , "formula")) s$thresh)
  unname(Filter(Negate(is.null) , f))
}

# check the object with the design, and collect what the measures need:
#   x        the variables, as numbers (numeric and ordered) or as TRUE and FALSE if deprived
#   thresh   the thresholds of the numeric dimensions: one number, one for each row, or NULL
#            if it is relative
#   missing  matrix with the missing values
#   w , wf   the weights of the domain and of the full sample
# only the rows of the domain are checked, except for relative thresholds. with `gaps`, all
# dimensions must have a gap to the threshold.
check_multidimensional <- function(md , design , gaps = FALSE) {
  if (!inherits(md , "multidimensional"))
    stop("md= must be an object created by multidimensional(). see ?multidimensional." , call. = FALSE)
  check_design(design , prepared = TRUE , reason = "multidimensional measures need the weights of the full sample. ")
  if (any(is_relative(md))) check_srvyr(design)

  variables <- design$variables
  w <- as.vector(weights(design , "sampling"))
  wf <- full_sample_weights(design)
  domain <- w != 0
  full <- wf != 0

  x <- thresh <- problems <- list()
  for (v in names(md)) {
    spec <- md[[v]]
    y <- variables[[v , exact = TRUE]]
    checked <- if (is.null(y)) "is not in the design" else check_dimension(y , spec , domain , full , gaps)
    if (is.character(checked)) {
      problems[[v]] <- checked
      next
    }
    x[[v]] <- checked$x
    if (checked$integer)
      warning(
        "`" , v , "` is an integer and was converted to numeric. check that it is a quantity, such as years of schooling, and not a category code." ,
        call. = FALSE
      )
    if (spec$type == "absolute") {
      z <- spec$thresh
      if (inherits(z , "formula")) {
        z <- variables[[as.character(z[[2]]) , exact = TRUE]]
        if (is.null(z)) problems[[v]] <- paste0("the variable of its threshold, " , quoted(as.character(spec$thresh[[2]])) , ", is not in the design")
        else if (!is.numeric(z)) problems[[v]] <- paste0("the variable of its threshold, " , quoted(as.character(spec$thresh[[2]])) , ", is not numeric")
        z <- as.vector(z)
      }
      if (gaps && is.numeric(z) && any(rows_of(z , domain) <= 0 , na.rm = TRUE))
        problems[[v]] <- "the threshold must be positive with g > 0"
      thresh[[v]] <- z
    }
  }
  stop_problems(problems)

  missing <-
    vapply(names(md) , function(v) is.na(x[[v]]) | is.na(rep_len(if (is.null(thresh[[v]])) 0 else thresh[[v]] , length(w))) , logical(length(w)))
  missing <- matrix(missing , length(w) , length(md) , dimnames = list(NULL , names(md)))

  list(x = x , thresh = thresh , missing = missing , w = w , wf = wf , specs = unclass(md)[names(md)])
}

# one variable, with the values that are needed for its type, or a text with the problem
check_dimension <- function(y , spec , domain , full , gaps) {
  if (!is.null(dim(y))) return("must have one column")
  if (inherits(y , "labelled") || inherits(y , "haven_labelled"))
    return("is a 'labelled' variable. convert it with factor() or as.numeric()")
  if (spec$type == "none") return("has no threshold")
  if (gaps && !(spec$type %in% c("absolute" , "relative")))
    return("only numeric dimensions have a gap to the threshold. use g = 0")
  kind <-
    if (is.ordered(y)) "an ordered factor" else if (is.factor(y)) "a factor"
    else if (is.character(y)) "text" else if (is.logical(y)) "logical"
    else if (is.numeric(y)) "numeric" else "of a type that is not supported"
  result <- function(x , integer = FALSE) list(x = x , integer = integer)
  right <-
    switch(
      kind ,
      "an ordered factor" = "the name of a level" ,
      "a factor" = , "text" = "list( deprived = ), with the categories that mean deprivation" ,
      logical = "TRUE or FALSE" ,
      numeric = "a number, or TRUE or FALSE if it only has 0 and 1"
    )
  wrong <- paste0("the variable is " , kind , if (is.null(right)) ". convert it first" else paste0(", so its threshold must be " , right))

  if (spec$type %in% c("absolute" , "relative")) {
    if (kind != "numeric") return(wrong)
    x <- as.numeric(y)
    if (gaps && any(x[domain] < 0 , na.rm = TRUE)) return("has negative values, which g > 0 does not accept")
    return(result(x , integer = is.integer(y)))
  }

  if (spec$type == "ordered") {
    if (kind %in% c("a factor" , "text")) return("the variable is not ordered, so its threshold must be list( deprived = ), with the categories that mean deprivation. to use the name of a level, convert it with ordered(), with the levels from worst to best")
    if (kind != "an ordered factor") return(wrong)
    position <- match(spec$level , levels(y))
    if (is.na(position)) return(paste0("level " , dQuote(spec$level , FALSE) , " does not exist"))
    if (position == 1) return(paste0("level " , dQuote(spec$level , FALSE) , " is the lowest one, so nobody would be deprived"))
    return(result(as.integer(y) < position))
  }

  if (spec$type == "categories") {
    if (!(kind %in% c("an ordered factor" , "a factor" , "text"))) return(wrong)
    unknown <- setdiff(spec$deprived , if (is.factor(y)) levels(y) else unique(y))
    if (length(unknown) > 0)
      return(paste(if (length(unknown) == 1) "category" else "categories" , paste(dQuote(unknown , FALSE) , collapse = ", ") , if (length(unknown) == 1) "does not exist" else "do not exist"))
    x <- as.character(y) %in% spec$deprived
    x[is.na(y)] <- NA
    return(result(x))
  }

  # logical
  if (!(kind %in% c("logical" , "numeric"))) return(wrong)
  if (!all(y[domain] %in% c(0 , 1 , NA))) return("has values other than 0 and 1, so the threshold cannot be TRUE or FALSE")
  result(as.vector(y == spec$value))
}

# estimated thresholds of the relative dimensions, from everyone in the full sample with a
# known value. returns the value and the linearized variable of each one.
relative_thresholds <- function(data , design , bandwidth = "N" , keep = FALSE) {
  relative <- names(data$specs)[vapply(data$specs , function(s) s$type == "relative" , NA)]
  problems <- list()
  rval <- list()
  for (v in relative) {
    spec <- data$specs[[v]]
    y <- data$x[[v]]
    wf <- data$wf
    if (keep && anyNA(y[wf != 0])) {
      rval[[v]] <- list(value = NA_real_ , lin = rep(NA_real_ , length(y)))
      next
    }
    wf[is.na(y)] <- 0
    y[wf == 0] <- 0
    rval[[v]] <- relative_threshold(y , wf , spec$type_thresh , NULL , spec$percent , spec$quantiles , design , bandwidth)
    if (!isTRUE(rval[[v]]$value > 0) || !is.finite(rval[[v]]$value))
      problems[[v]] <- paste0("the relative threshold is " , number(rval[[v]]$value) , ", and must be positive")
  }
  stop_problems(problems)
  rval
}

# who is deprived in dimension v, with the threshold `th` in numeric dimensions. missing
# values stay missing.
deprived_in <- function(data , v , th = data$thresh[[v]] , rows = NULL) {
  x <- data$x[[v]]
  if (!is.null(rows)) {
    x <- x[rows]
    if (!is.null(th)) th <- rows_of(th , rows)
  }
  if (is.logical(x)) x else is_poor(x , th , data$specs[[v]]$strict)
}

# matrix with the deprivations of the selected rows
deprivation_matrix <- function(data , relative , rows) {
  dep <- vapply(names(data$specs) , function(v)
    deprived_in(data , v , if (is.null(relative[[v]])) data$thresh[[v]] else relative[[v]]$value , rows) , logical(length(rows)))
  matrix(dep , length(rows) , length(data$specs) , dimnames = list(NULL , names(data$specs)))
}

# warn if nobody or everybody is deprived in a dimension, in the full sample
warn_extremes <- function(dep) {
  none <- colSums(dep , na.rm = TRUE) == 0
  all <- colSums(!dep , na.rm = TRUE) == 0
  known <- colSums(!is.na(dep)) > 0
  text <-
    c(
      if (any(none & known)) paste("nobody is deprived in" , quoted(colnames(dep)[none & known])) ,
      if (any(all & known)) paste("everybody is deprived in" , quoted(colnames(dep)[all & known]))
    )
  if (length(text) > 0)
    warning(
      paste(text , collapse = ", and ") ,
      ". check the thresholds, such as an income in another unit, or ordered levels that do not go from worst to best." ,
      call. = FALSE
    )
}
