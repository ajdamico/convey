#' checks of the dimensions of a multidimensional poverty measure
#'
#' Shows, before a measure is estimated, who is poor with each value of the poverty cutoff, how many people are deprived in each dimension, how the missing values add up, and how the dimensions overlap.
#'
#' @param object an object created by \code{\link{multidimensional}}
#' @param design a design object of class \code{survey.design} or class \code{svyrep.design} from the \code{survey} library, prepared with \code{\link{convey_prep}}. Only \code{type = "k"} works without it.
#' @param type the check: \code{"k"}, \code{"dimensions"}, \code{"missing"} or \code{"overlap"} (see Details)
#' @param by with \code{type = "k"}, a formula with the variables that define groups, such as \code{~ region}
#' @param na.rm what to do with people with a missing dimension, as in \code{\link{multidimensional}}. If it is \code{NA}, the default, the choice of \code{object} is used. The types \code{"missing"} and \code{"overlap"} do not use it.
#' @param plot if \code{TRUE}, also draw the graph
#' @param x an object returned by \code{summary}
#' @param n the number of dimensions or, with \code{type = "overlap"}, of pairs to print
#' @param ... in \code{plot}, arguments of the function that draws the graph. The other methods do not use them, and \code{summary} gives an error.
#'
#' @details
#' All the results are point estimates, without standard errors. They do not tell whether the differences between groups or between values of \code{k} are larger than the sampling error. For that, use \code{\link{svyafc}}.
#'
#' With \code{type = "k"}, there is one row for each value of \code{k} that gives a different result: the counts that the weights can produce. Any \code{k} between two of them gives the result of the larger one. Each row has the combinations of deprivations that make a person poor and, if there is a design, the poverty rate (\code{H}), the intensity (\code{A}) and the adjusted headcount ratio (\code{M0}). If there are more than 20 of these counts, the combinations are left out. If there are more than 60, or too many combinations to compute, the table only has some values: 12 equally spaced ones and the \code{k} of \code{object}. Other values can then give other results, and a line below the table says so. With \code{by}, it has the estimates of each group, and says for which values of \code{k} the order of the groups by \code{M0} stays the same.
#'
#' The table does not recommend a value. Which deprivations make a person poor is a normative choice. The global Multidimensional Poverty Index uses one third of the total weight (Alkire and others, 2015, section 5.6). With one block for each dimension of that index, it is \code{k = 1}.
#'
#' With \code{type = "dimensions"}, there is one row for each dimension, with the threshold, estimated if it is relative, the share of the population deprived among the ones with a known value, and the share with a missing value.
#'
#' With \code{type = "missing"}, the table has the number of people in the sample with a missing value in each dimension, in the diagonal, and in each pair of dimensions. Below it are the number of people by number of missing dimensions, and the number that each choice of \code{na.rm} would use.
#'
#' With \code{type = "overlap"}, there is one row for each pair of dimensions, with the share of the population deprived in both, among the ones with both values known, and the overlap: that share divided by the smaller of the two deprivation rates (Alkire and others, 2015, equation 7.2). An overlap of 1 means that everyone deprived in the rarer dimension is also deprived in the other, so the two may count the same deprivation twice.
#'
#' @return an object of class \code{summary.multidimensional}, a list with the \code{type} and the \code{table}, which \code{print} and \code{plot} use.
#'
#' @author Guilherme Jacob, Djalma Pessoa, and Anthony Damico
#'
#' @seealso \code{\link{multidimensional}}, \code{\link{svyafc}}, \code{\link{svyafcdec}}
#'
#' @references Sabina Alkire, James Foster, Suman Seth, Maria Emma Santos, Jose Manuel Roche and Paola Ballon (2015).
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
#'     weights = c( 2 , 1 , 1 ) ,
#'     na.rm = "omit"
#'   )
#'
#' # the values of k that make a difference, without and with data
#' summary( md )
#' summary( md , des_eusilc )
#' summary( md , des_eusilc , by = ~ rb090 )
#'
#' summary( md , des_eusilc , type = "dimensions" )
#' summary( md , des_eusilc , type = "missing" )
#' summary( md , des_eusilc , type = "overlap" , plot = TRUE )
#'
#' @export
summary.multidimensional <-
  function(object ,
           design = NULL ,
           type = c("k" , "dimensions" , "missing" , "overlap") ,
           by = NULL ,
           na.rm = NA ,
           plot = FALSE ,
           ...) {
    type <- match.arg(type)
    if (...length() > 0) {
      extra <- names(list(...))
      stop(
        "summary() of these objects has no " , if (is.null(extra) || any(extra == "")) "other arguments" else paste0(extra , "=" , collapse = " or ") , "." ,
        if ("k" %in% extra) " the table shows all the cutoffs. to mark one of them, use summary( update( md , k = ) , design )."
      )
    }
    if (!is.null(by) && (type != "k" || is.null(design)))
      stop('by= is only for type = "k", with a design.')
    if (!is.null(by) && !inherits(by , "formula"))
      stop("by= must be a formula, such as ~ region.")

    if (is.null(design)) {
      if (type != "k") stop("design= is needed with type = \"" , type , "\".")
      rval <- summary_k(object)
    } else {
      design <- do.call(load_variables , c(list(design , stats::formula(object) , by) , threshold_formulas(object)))
      # these two count the missing values, or leave them out in each pair
      if (type %in% c("missing" , "overlap")) na.rm <- "not deprived"
      cutoffs <- k_values(object)
      afc <- afc_setup(object , design , cutoffs$k , na.rm = na.rm , quiet = TRUE)
      rval <-
        switch(
          type ,
          k = summary_k(object , afc , by , design , cutoffs) ,
          dimensions = summary_dimensions(afc) ,
          missing = summary_missing(afc) ,
          overlap = summary_overlap(afc)
        )
    }
    rval <- c(list(type = type) , rval , list(md = object))
    class(rval) <- "summary.multidimensional"
    if (plot) plot(rval)
    rval
  }


### values of k -------------------------------------------------------------------

# the values of k that make a difference. only the weights matter, so dimensions with the
# same weight are counted together, in classes.
#   k      the values
#   who    who is poor with each one, or NULL if there are more than `described`
#   exact  if FALSE, there are too many values, and k has only some: 12 equally spaced ones
#          and the k of the object
k_values <- function(md , described = 20 , most = 60) {
  w <- weights(md)
  total <- sum(w)
  tolerance <- count_tolerance(total)
  class <- match(signif(w , 10) , unique(signif(w , 10)))
  sizes <- as.vector(table(class))
  spaced <- total * seq_len(12) / 12
  chosen <- attr(md , "k")
  if (!is.na(chosen) && chosen > tolerance && all(abs(spaced - chosen) > tolerance)) spaced <- sort(c(spaced , chosen))
  grid <- list(k = spaced , who = NULL , exact = FALSE)
  if (prod(sizes + 1) > 5000) return(grid)

  # number of deprivations in each class, in all the combinations
  combinations <- as.matrix(expand.grid(lapply(sizes , function(n) 0:n)))
  value <- unique(signif(w , 10))
  value <- as.vector(tapply(w , class , function(x) x[1]))
  sums <- drop(combinations %*% value)
  k <- sort(sums[sums > tolerance])
  k <- k[c(TRUE , diff(k) > tolerance)]
  if (length(k) > most) return(grid)
  who <- if (length(k) <= described) vapply(k , function(z) who_is_poor(z , combinations , sums , value , class , names(w) , tolerance) , "")
  list(k = k , who = who , exact = TRUE)
}

# the smallest combinations of deprivations that reach k, in words
who_is_poor <- function(k , combinations , sums , value , class , labels , tolerance) {
  d <- length(labels)
  smallest <- sums >= k - tolerance
  # without any of its deprivations, a smallest combination does not reach k
  smallest[smallest] <- vapply(which(smallest) , function(i)
    sums[i] - min(value[combinations[i ,] > 0]) < k - tolerance , NA)
  sets <- combinations[smallest , , drop = FALSE]

  if (all(rowSums(sets) == 1) && nrow(sets) == length(value)) return("any deprivation")
  if (nrow(sets) == 1 && sum(sets) == d) return(paste("all" , d , "dimensions"))
  if (length(value) == 1) return(paste("any" , sets[1 , 1] , "of the" , d , "dimensions"))

  sizes <- as.vector(table(class))
  one <- function(n) {
    alone <- sum(n) == 1
    parts <- vapply(which(n > 0) , function(j) {
      these <- labels[class == j]
      if (n[j] == sizes[j]) return(paste(these , collapse = " + "))
      if (n[j] > 1) return(paste0(n[j] , " of (" , paste(these , collapse = ", ") , ")"))
      text <- paste(these , collapse = " or ")
      if (alone) text else paste0("(" , text , ")")
    } , "")
    paste0(paste(parts , collapse = " + ") , if (alone) " alone")
  }
  # the heaviest first
  sets <- sets[order(rowSums(sets) , -apply(sets , 1 , function(n) max(value[n > 0]))) , , drop = FALSE]
  paste(apply(sets , 1 , one) , collapse = "; ")
}

summary_k <- function(md , afc = NULL , by = NULL , design = NULL , cutoffs = k_values(md)) {
  table <- data.frame(k = cutoffs$k)
  if (!is.null(cutoffs$who)) table$who <- cutoffs$who
  if (is.null(afc)) return(list(table = table , exact = cutoffs$exact))

  estimates <- function(rows) {
    m <- afc_estimates(afc_means(afc$values[rows , , drop = FALSE] , afc$w[afc$rows][rows]))
    m[is.nan(m)] <- NA
    m <- matrix(m , ncol = 3 , byrow = TRUE , dimnames = list(NULL , c("H" , "A" , "M0")))
    as.data.frame(m)
  }
  if (is.null(by)) return(list(table = cbind(table , estimates(TRUE)) , exact = cutoffs$exact , missing = afc$missing , na.rm = afc$na.rm))

  groups <- model.frame(by , design$variables , na.action = na.pass)[afc$rows , , drop = FALSE]
  group <- droplevels(interaction(groups))
  levels <- levels(group)
  if (length(levels) == 0) stop("by= has no groups in the domain.")
  results <- lapply(levels , function(z) cbind(data.frame(k = table$k , group = z) , estimates(which(group == z))))
  results <- do.call(rbind , results)
  results$group <- factor(results$group , levels)
  M0 <- matrix(results$M0 , ncol = length(levels))
  # equal values in two groups have no order, so rounding errors must not give one
  orders <- apply(M0 , 1 , function(m) if (anyNA(m)) NA else paste(rank(-round(m , 12) , ties.method = "min") , collapse = " "))
  list(table = results , exact = cutoffs$exact , who = table , orders = orders , missing = afc$missing , na.rm = afc$na.rm)
}


### the other checks --------------------------------------------------------------

# deprivations of the domain, with the missing values
known_deprivations <- function(afc) {
  dep <- deprivation_matrix(afc$data , afc$relative , afc$rows)
  dep[afc$data$missing[afc$rows , , drop = FALSE]] <- NA
  dep
}

summary_dimensions <- function(afc) {
  data <- afc$data
  # everyone in the domain, also the people left out because of other dimensions
  afc$rows <- which(data$w != 0)
  dep <- known_deprivations(afc)
  w <- data$w[afc$rows]
  table <- as.data.frame(afc$md)
  table$threshold <- afc_threshold_values(afc)
  table$rate <- unname(apply(dep , 2 , function(z) sum((w * z)[!is.na(z)]) / sum(w[!is.na(z)])))
  table$rate[is.nan(table$rate)] <- NA
  table$missing <- unname(colSums(w * is.na(dep)) / sum(w))
  list(table = table)
}

summary_missing <- function(afc) {
  rows <- which(afc$data$w != 0)
  w <- afc$data$w[rows]
  missing <- afc$data$missing[rows , , drop = FALSE]
  people <- rowSums(missing)
  number <- 0:max(people , 0)
  complete <- people == 0
  list(
    table = crossprod(1 * missing) ,
    people = data.frame(
      missing = number ,
      people = vapply(number , function(i) sum(people == i) , 0) ,
      share = vapply(number , function(i) sum(w[people == i]) / sum(w) , 0)
    ) ,
    left = data.frame(
      na.rm = c("keep" , "omit" , "not deprived") ,
      people = c(length(rows) , sum(complete) , length(rows)) ,
      share = c(1 , sum(w[complete]) / sum(w) , 1)
    )
  )
}

summary_overlap <- function(afc) {
  if (length(afc$md) < 2) stop("the overlap needs at least two dimensions.")
  dep <- known_deprivations(afc)
  w <- afc$w[afc$rows]
  # sums over the people with both values known
  known <- 1 * !is.na(dep)
  dep[is.na(dep)] <- FALSE
  N <- crossprod(known , w * known)
  both <- crossprod(dep , w * dep) / N
  rate <- crossprod(dep , w * known) / N
  overlap <- both / pmin(rate , t(rate))
  overlap[!is.finite(overlap)] <- NA
  pairs <- which(upper.tri(both) , arr.ind = TRUE)
  table <-
    data.frame(
      dimension1 = colnames(dep)[pairs[, 1]] ,
      dimension2 = colnames(dep)[pairs[, 2]] ,
      rate1 = rate[pairs] ,
      rate2 = t(rate)[pairs] ,
      both = both[pairs] ,
      overlap = overlap[pairs]
    )
  table <- table[order(-table$overlap) , ]
  rownames(table) <- NULL
  list(table = table , matrix = overlap)
}


### print -------------------------------------------------------------------------

#' @rdname summary.multidimensional
#' @export
print.summary.multidimensional <- function(x , n = if (x$type == "overlap") 10 else 20 , ...) {
  switch(
    x$type ,
    k = print_k(x) ,
    dimensions = {
      cat("Deprivation in each dimension\n\n")
      t <- x$table
      threshold <- ifelse(is.na(t$threshold) , "" , number(t$threshold , 7))
      print_dimensions(
        t ,
        list("deprived if" = t$deprived , threshold = threshold , deprived = share(t$rate , 1) , missing = share(t$missing , 1)) ,
        n
      )
    } ,
    missing = {
      cat("People with missing values, by pair of dimensions\n\n")
      shown <- seq_len(min(n , ncol(x$table)))
      print(x$table[shown , shown , drop = FALSE])
      if (ncol(x$table) > length(shown)) cat("... and" , ncol(x$table) - length(shown) , "more dimensions (use n = to show them)\n")
      cat("\nPeople, by number of missing dimensions\n\n")
      # without the numbers of missing dimensions that nobody has
      t <- x$people[x$people$people > 0 | x$people$missing == 0 , ]
      t$share <- share(t$share , 1)
      print(t , row.names = FALSE)
      cat("\nPeople used with each choice of na.rm\n\n")
      t <- x$left
      t$share <- share(t$share , 1)
      print(t , row.names = FALSE)
      if (x$left$people[2] < x$left$people[1]) cat("\nwith \"keep\", the estimates are NA\n")
    } ,
    overlap = {
      cat("Overlap between dimensions: people deprived in both, as a share of the rarer deprivation\n\n")
      t <- x$table[seq_len(min(n , nrow(x$table))) , ]
      print(
        data.frame(
          dimensions = format(paste(t$dimension1 , "and" , t$dimension2)) ,
          both = share(t$both , 1) ,
          overlap = formatC(t$overlap , format = "f" , digits = 2)
        ) ,
        row.names = FALSE
      )
      if (nrow(x$table) > nrow(t)) cat("... and" , nrow(x$table) - nrow(t) , "more pairs (use n = to show them)\n")
    }
  )
  invisible(x)
}

print_k <- function(x) {
  t <- if (is.null(x$who)) x$table else x$who
  chosen <- attr(x$md , "k")
  # the first value that gives the same result as the one of the object
  row <- if (!is.na(chosen)) which(t$k >= chosen - count_tolerance(sum(weights(x$md))))[1] else NA
  mark <- ifelse(seq_len(nrow(t)) %in% row , "*" , "")
  cells <- data.frame(" " = mark , k = number(t$k) , check.names = FALSE)

  if (is.null(x$who)) {
    if (!is.null(t$who)) cells[["who is poor"]] <- format(t$who)
    if (!is.null(t$H)) {
      cells$H <- share(t$H , 1)
      cells$A <- formatC(t$A , format = "f" , digits = 2)
      cells$M0 <- formatC(t$M0 , format = "f" , digits = 3)
    }
    print(cells , row.names = FALSE)
  } else {
    if (!is.null(t$who)) {
      print(cbind(cells , "who is poor" = format(t$who)) , row.names = FALSE)
      cat("\n")
    }
    levels <- levels(x$table$group)
    for (v in c("H" , "A" , "M0")) {
      m <- matrix(x$table[[v]] , ncol = length(levels) , dimnames = list(paste("k =" , number(t$k)) , levels))
      cat(v , "\n" , sep = "")
      print(round(m , 3))
      cat("\n")
    }
    # consecutive values of k with the same order
    order <- ifelse(is.na(x$orders) , "" , x$orders)
    runs <- rle(order)
    last <- cumsum(runs$lengths)
    first <- last - runs$lengths + 1
    text <- ifelse(first == last , number(t$k[first]) , paste(number(t$k[first]) , "to" , number(t$k[last])))
    text <- text[runs$values != ""]
    if (length(text) == 1)
      cat("order of the groups by M0: the same for k = " , text , "\n" , sep = "")
    else if (length(text) > 1)
      cat("order of the groups by M0: the same within each of these ranges of k: " , paste(text , collapse = "; ") , "\n" , sep = "")
  }
  if (!is.na(row)) cat("\n* the k of the object, " , number(chosen) , "\n" , sep = "")
  if (!x$exact) cat("\nthese are only some of the values of k. others can give other results: see svyafc( md , design , k = )\n")
  if (!is.null(x$na.rm) && x$na.rm != "keep") cat("\n" , missing_text(x$missing) , "\n" , sep = "")
  if (!is.null(x$na.rm) && x$na.rm == "keep" && x$missing$people > 0)
    cat("\n" , x$missing$people , ' people have a missing dimension, so the estimates are NA. see type = "missing", and na.rm=.\n' , sep = "")
}


### graphs ------------------------------------------------------------------------

# colors that people with color blindness can tell apart, always in this order. with more
# groups than colors, all have the first one, and the labels tell them apart
graph_colors <- function(n) {
  colors <- c("#257de0" , "#f47230" , "#00b894" , "#f2a600" , "#ee7fac" , "#008a17" , "#6a4ce2" , "#ec4647")
  if (n > length(colors)) rep(colors[1] , n) else colors[seq_len(n)]
}

# run a graph with other margins, and restore them
with_margins <- function(left , top , expr , ...) {
  old <- graphics::par(mar = c(4 , left , top , 1) , ...)
  on.exit(graphics::par(old))
  expr
}

# margin, in lines, for horizontal labels
label_lines <- function(labels) min(1.5 + 0.5 * max(nchar(labels)) , 15)

# horizontal bars, one for each dimension, by block. used by plot() of the object, of the
# summary of the dimensions and of the decompositions. `se` adds confidence intervals, and
# `behind` has the values of gray bars drawn behind the others.
plot_dimensions <- function(values , labels , blocks , xlab , text , main , se = NULL , behind = NULL , ...) {
  shown <- if (is.null(blocks)) seq_along(values) else order(match(blocks , unique(blocks)))
  groups <- if (is.null(blocks)) rep(1 , length(values)) else match(blocks , unique(blocks))
  colors <- graph_colors(max(groups))[groups]
  # the first dimension at the top, with a space between the blocks
  shown <- rev(shown)
  space <- c(0.2 , ifelse(diff(groups[shown]) != 0 , 0.8 , 0.2))[seq_along(shown)]
  legend <- !is.null(blocks)
  with_margins(label_lines(labels) , if (legend) 5 else 3 , {
    half <- if (is.null(se)) 0 * values else ifelse(is.na(se) , 0 , stats::qnorm(0.975) * se)
    # the labels are after the bars and the intervals
    end <- pmax(values + half , if (is.null(behind)) values else behind)
    limit <- max(end , na.rm = TRUE)
    if (!is.finite(limit) || limit == 0) limit <- 1
    bars <- function(y , color , ...)
      graphics::barplot(y[shown] , horiz = TRUE , las = 1 , col = color , border = NA , space = space , ...)
    middle <- bars(
      if (is.null(behind)) values else behind , if (is.null(behind)) colors[shown] else "#c2c2c2" ,
      names.arg = labels[shown] , xlim = c(0 , (if (is.null(behind)) 1.15 else 1.3) * limit) , xlab = xlab , ...
    )
    if (!is.null(behind)) bars(values , colors[shown] , add = TRUE , axes = FALSE)
    if (!is.null(se))
      graphics::segments(pmax(values - half , 0)[shown] , middle , (values + half)[shown] , middle , col = "#191919" , lwd = 1.5)
    graphics::text(end[shown] , middle , text[shown] , pos = 4 , cex = 0.8 , col = "#191919" , xpd = NA)
    graphics::title(main = main , line = if (legend) 3 else 1)
    if (legend)
      graphics::legend(
        "top" , legend = unique(blocks) , fill = graph_colors(max(groups)) , border = NA , bty = "n" ,
        horiz = max(groups) <= 4 , ncol = if (max(groups) <= 4) 1 else 4 , inset = c(0 , -0.12) , xpd = NA , cex = 0.8
      )
  })
  invisible(NULL)
}

#' @rdname multidimensional
#' @export
plot.multidimensional <- function(x , ...) {
  tab <- as.data.frame(x)
  plot_dimensions(tab$weight , tab$dimension , tab$block , "weight" , share(tab$share) , "Weights of the dimensions" , ...)
  invisible(x)
}

# grid of dimensions by dimensions, darker for larger values
plot_grid <- function(m , text , main , limit = max(m , na.rm = TRUE) , ...) {
  d <- ncol(m)
  colors <- grDevices::colorRampPalette(c("#ffffff" , "#84b9f3" , "#257de0" , "#0e3d7e"))(101)
  if (!is.finite(limit) || limit == 0) limit <- 1
  lines <- label_lines(colnames(m))
  with_margins(lines , 3 , {
    # the first dimension at the top
    graphics::image(
      seq_len(d) , seq_len(d) , t(m[rev(seq_len(d)) , , drop = FALSE]) / limit , col = colors , zlim = c(0 , 1) ,
      axes = FALSE , xlab = "" , ylab = "" , main = main , ...
    )
    graphics::axis(1 , seq_len(d) , colnames(m) , las = if (d > 5) 2 else 1 , tick = FALSE , cex.axis = 0.8)
    graphics::axis(2 , seq_len(d) , rev(colnames(m)) , las = 1 , tick = FALSE , cex.axis = 0.8)
    graphics::abline(h = seq_len(d + 1) - 0.5 , v = seq_len(d + 1) - 0.5 , col = "#ffffff" , lwd = 2)
    # with many dimensions, the numbers do not fit
    if (d <= 12) {
      dark <- !is.na(m) & m / limit > 0.55
      graphics::text(col(m) , d + 1 - row(m) , text , cex = 0.8 , col = ifelse(dark , "#ffffff" , "#191919"))
    }
  })
  invisible(NULL)
}

#' @rdname summary.multidimensional
#' @importFrom graphics plot
#' @export
plot.summary.multidimensional <- function(x , ...) {
  blocks <- attr(x$md , "blocks")
  by.block <- if (is.null(blocks)) names(x$md) else names(blocks)[order(match(blocks , unique(blocks)))]
  t <- x$table
  switch(
    x$type ,
    k = plot_k(x , ...) ,
    dimensions = plot_dimensions(t$rate , t$dimension , t$block , "share of population deprived" , share(t$rate) , "People deprived in each dimension" , ...) ,
    missing = {
      m <- t[by.block , by.block , drop = FALSE]
      plot_grid(m , format(m , trim = TRUE) , "People with missing values" , ...)
    } ,
    overlap = {
      m <- x$matrix[by.block , by.block]
      diag(m) <- NA
      text <- formatC(m , format = "f" , digits = 2)
      text[is.na(m)] <- ""
      plot_grid(m , text , "Overlap between dimensions" , limit = 1 , ...)
    }
  )
  invisible(x)
}

# estimates by k, as steps: the result does not change between two values of the table, if it
# has all of them
plot_k <- function(x , ...) {
  t <- x$table
  if (is.null(t$H)) stop("the graph of the estimates by k needs a design, such as in summary( md , design ).")
  k <- unique(t$k)
  chosen <- attr(x$md , "k")
  # the points are the values of the table, at the end of each step. if the table has only
  # some of the values, where the other steps are is not known, so lines join the points
  steps <- function(y , color) {
    if (x$exact) graphics::lines(c(0 , k) , c(y[1] , y) , type = "S" , col = color , lwd = 2)
    else graphics::lines(k , y , col = color , lwd = 2)
    graphics::points(k , y , pch = 19 , col = color)
  }
  frame <- function(top , main , ylab) {
    graphics::plot(
      NULL , xlim = c(0 , max(k)) , ylim = c(0 , top) , xlab = "k" , ylab = ylab , main = main , las = 1 , bty = "n" , ...
    )
    graphics::grid(nx = NA , ny = NULL , col = "#e7e7e7" , lty = 1)
    if (!is.na(chosen)) graphics::abline(v = chosen , col = "#666666" , lty = 2)
  }

  if (is.null(t$group)) {
    colors <- graph_colors(3)
    with_margins(4.5 , 5 , {
      frame(1 , "" , "estimate")
      graphics::title("Estimates by poverty cutoff" , line = 3)
      for (i in 1:3) steps(t[[c("H" , "A" , "M0")[i]]] , colors[i])
      graphics::legend("top" , c("H" , "A" , "M0") , col = colors , lwd = 2 , bty = "n" , horiz = TRUE , inset = c(0 , -0.12) , xpd = NA)
    })
    return(invisible(NULL))
  }

  levels <- levels(t$group)
  if (length(levels) > 8) stop("the graph has at most 8 groups. choose some of them with subset().")
  colors <- graph_colors(length(levels))
  with_margins(4.5 , 5 , mfrow = c(1 , 3) , {
    for (v in c("H" , "A" , "M0")) {
      frame(if (all(is.na(t[[v]]))) 1 else max(t[[v]] , na.rm = TRUE) , v , "")
      for (i in seq_along(levels)) steps(t[[v]][t$group == levels[i]] , colors[i])
      if (v == "H") graphics::legend("topright" , levels , col = colors , lwd = 2 , bty = "n")
    }
  })
  invisible(NULL)
}


# estimates of svyafc() with confidence intervals of 95%: by k, or the three estimates
#' @rdname svyafc
#' @export
plot.cvyafc <- function(x , ...) {
  if (is.list(x)) x <- x[[1]]
  p <- attr(x , "parameters")
  est <- coef(x)
  half <- stats::qnorm(0.975) * sqrt(diag(as.matrix(attr(x , "var"))))
  if (all(is.na(est))) stop("there is nothing to draw, because all the estimates are missing.")
  low <- pmax(est - half , 0)
  high <- est + half
  labels <- if (length(p$k) == 1) names(est) else sub("_[^_]*$" , "" , names(est)[1:3])
  colors <- graph_colors(3)
  top <- max(1 , high , na.rm = TRUE)

  with_margins(4.5 , 5 , {
    if (length(p$k) == 1) {
      graphics::plot(1:3 , est , xlim = c(0.5 , 3.5) , ylim = c(0 , top) , xaxt = "n" , las = 1 , bty = "n" , type = "n" , xlab = "" , ylab = "estimate" , ...)
      graphics::grid(nx = NA , ny = NULL , col = "#e7e7e7" , lty = 1)
      graphics::segments(1:3 , low , 1:3 , high , col = colors , lwd = 2)
      graphics::points(1:3 , est , pch = 19 , col = colors , cex = 1.3)
      graphics::text(1:3 , est , formatC(est , format = "f" , digits = 3) , pos = 4 , cex = 0.8 , col = "#191919")
      graphics::axis(1 , 1:3 , labels , tick = FALSE)
      graphics::title("Estimates and 95% confidence intervals" , line = 3)
    } else {
      order <- order(p$k)
      k <- p$k[order]
      graphics::plot(NULL , xlim = range(0 , k) , ylim = c(0 , top) , las = 1 , bty = "n" , xlab = "k" , ylab = "estimate" , ...)
      graphics::grid(nx = NA , ny = NULL , col = "#e7e7e7" , lty = 1)
      for (i in 1:3) {
        these <- seq(i , length(est) , 3)[order]
        graphics::segments(k , low[these] , k , high[these] , col = colors[i] , lwd = 2)
        graphics::lines(k , est[these] , col = colors[i] , lwd = 2)
        graphics::points(k , est[these] , pch = 19 , col = colors[i])
      }
      graphics::title("Estimates and 95% confidence intervals, by poverty cutoff" , line = 3)
      graphics::legend("top" , labels , col = colors , lwd = 2 , bty = "n" , horiz = TRUE , inset = c(0 , -0.12) , xpd = NA)
    }
  })
  invisible(x)
}

# parts of svyafcdec() with confidence intervals of 95%
#' @rdname svyafcdec
#' @export
plot.cvyafcdec <- function(x , ...) {
  if (is.list(x)) x <- x[[1]]
  p <- attr(x , "parameters")
  est <- coef(x)
  if (all(is.na(est))) stop("there is nothing to draw, because all the estimates are missing.")
  blocks <- if (p$type == "subgroup" || p$level == "block") NULL else attr(x , "dimensions")$block
  xlab <- switch(p$type , contribution = , subgroup = "share of the index" , poor = "share of the poor" , "share of population")
  main <-
    switch(
      p$type ,
      contribution = paste("Contribution of each" , p$level) ,
      raw = "People deprived in each dimension" ,
      censored = "People poor and deprived (gray: all the deprived)" ,
      poor = "Deprivations of the poor" ,
      subgroup = "Contribution of each subgroup"
    )
  raw <- unname(attr(x , "extra")$raw)
  text <- share(unname(est))
  if (!is.null(raw)) text <- paste0(text , " (all: " , share(raw) , ")")
  plot_dimensions(
    unname(est) , names(est) , blocks , xlab , text , main ,
    se = unname(sqrt(diag(as.matrix(attr(x , "var"))))) , behind = raw , ...
  )
  invisible(x)
}
