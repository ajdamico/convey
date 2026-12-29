# Comparison with version 1.0.1. The calls are in reference-calls.R and the results of
# version 1.0.1 are in reference-1.0.1.rds. The results that were changed on purpose are in
# reference-changes.rds, with the new values, and are listed here with their reason.

reference_changes <-
  list(
    # svygpg() uses the labels of sex
    "labels of sex" = list(calls = "^gpg" , what = ".") ,
    # missing incomes, with a threshold relative to a quantile
    "missing incomes" = list(calls = "^(poormed|rmpg)[.]na$|[.]relq[.]na$" , what = "vcov|deff|se|linearized") ,
    # svyrmir() in post-stratified designs, where the standard errors were too small
    "svyrmir" = list(calls = "^rmir" , what = "vcov|se|linearized" , types = "lin.ps") ,
    # the linearized variable of the rows left out, with a weight of zero, is now zero
    "svyiqalpha" = list(calls = "^iqalpha" , what = "linearized" , types = "lin.ps") ,
    # the variability of a relative threshold in the replicates of svyfgtdec()
    "relative threshold of svyfgtdec" = list(calls = "^fgtdec.*rel" , what = "vcov|se" , types = "rep") ,
    # density at the quantile
    "density at the quantile" = list(calls = "relq" , what = "deff|linearized" , types = "rep") ,
    # the design effects at the quantiles 0 and 1, where the curve does not vary, and between
    # two quantiles, which were not symmetric
    "svylorenz" = list(calls = "^lorenz" , what = "deff")
  )

# reason of a change, or "" if the result must be the same
reason_of_change <- function(type , call , what) {
  for (k in names(reference_changes)) {
    r <- reference_changes[[k]]
    if ((is.null(r$types) || type %in% r$types) && grepl(r$calls , call) && grepl(r$what , what)) return(k)
  }
  ""
}

# results of the calls for one kind of design, as a list with one vector for each result
reference_results <- function(type , only = NULL) {
  e <- new.env()
  with_seed(1 , sys.source(test_path("reference-calls.R") , e))
  e$designs <- list()
  e$designs[[type]] <- e$make_design(type)
  names <- names(e$calls)
  if (!is.null(only)) names <- names[grepl(only , names)]
  sapply(names , function(name) e$run_call(type , name) , simplify = FALSE)
}

# results of one kind of design as a flat list of numbers, named type:call/part/what
flat_results <- function(type , results) {
  flat <- list()
  for (call in names(results)) for (part in names(results[[call]])) {
    r <- results[[call]][[part]]
    # the summary of the linearized variable is one vector. its number of rows is not
    # compared: since version 1.1.0, there is one for each row of the full sample.
    if (is.list(r$linearized)) r$linearized <- unlist(r$linearized[c("sum" , "sumsq" , "proj" , "rows")])
    for (what in names(r))
      if (length(r[[what]]) > 0)
        flat[[paste0(type , ":" , call , "/" , part , "/" , what)]] <- if (is.numeric(r[[what]])) as.vector(r[[what]]) else r[[what]]
  }
  flat
}

# tests of one kind of design: every result of version 1.0.1 is compared
expect_reference <- function(type , tolerance = 1e-10) {
  now <- flat_results(type , reference_results(type))
  before <- readRDS(test_path("reference-1.0.1.rds"))
  before <- before[startsWith(names(before) , paste0(type , ":"))]
  changes <- readRDS(test_path("reference-changes.rds"))
  changes <- changes[startsWith(names(changes) , paste0(type , ":"))]

  expect_gt(length(before) , 900)
  for (k in names(before)) {
    p <- strsplit(k , "[:/]")[[1]]
    if (k %in% names(changes))
      expect_false(reason_of_change(p[1] , p[2] , p[4]) == "" , info = paste(k , "has no reason to change"))
    expected <- if (k %in% names(changes)) changes[[k]] else before[[k]]
    expect_same_scale(now[[k]] , expected , tolerance , info = k)
  }
}
