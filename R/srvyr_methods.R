# functions of the srvyr package on designs prepared with convey_prep.
#
# why this file exists
#
#   srvyr does not use subset() or `[` in all its functions: it also reads and changes the
#   parts of the design. in a convey design, a domain has all the rows of the full sample,
#   and weights of zero outside it (see survey_methods.R), so srvyr would drop rows that
#   convey needs, or count rows outside the domain. three changes correct this:
#
#   1. filter()                  keeps all the rows, as subset() (srvyr_filter)
#   2. summarise(), reframe()    their groups have only the rows of the domain (srvyr_groups)
#   3. unweighted(),             read only the rows of the domain (`[[.convey.design`)
#      cur_svy_wts()
#
#   and one situation stops with an error: a measure with a relative threshold called inside
#   summarise(), because srvyr gives only the incomes of the group (check_srvyr).
#
# srvyr is not needed to use convey. nothing here runs if it is not loaded.
#
# what depends on the srvyr package (written for version 1.3.1)
#
#   - the generic subset_svy_vars, called by filter() and drop_na().
#   - the names in srvyr_verbs, which read the data with `$variables`.
#   - the name of the variable created by set_survey_vars().


# method of subset_svy_vars for convey.design. the conditions only see the rows of the
# domain that the design already has, so that income > mean(income) is about them.
srvyr_filter <- function(x , ... , .preserve = FALSE) {
  data <- x$variables
  data[[".convey_row"]] <- seq_len(nrow(data))
  if (!is.null(x$outside)) data <- data[!x$outside , ]
  data <- getExportedValue("dplyr" , "filter")(data , ... , .preserve = .preserve)

  x <- zero_weights(x , data[[".convey_row"]])
  if (inherits(x , "svyrep.design")) update_degf(x) else x
}

register_srvyr <- function(...)
  registerS3method("subset_svy_vars" , "convey.design" , srvyr_filter , envir = asNamespace("srvyr"))


# the data of a domain, with groups that have only the rows of the domain. n() counts the
# rows of the groups, and a group without rows does not appear. the data keeps all the rows.
srvyr_groups <- function(data , outside) {
  dplyr <- function(name) getExportedValue("dplyr" , name)
  groups <- dplyr("group_data")(data)
  groups$.rows[] <- lapply(groups$.rows , function(rows) rows[!outside[rows]])
  if (ncol(groups) > 1 && dplyr("group_by_drop_default")(data))
    groups <- groups[lengths(groups$.rows) > 0 , ]
  dplyr("new_grouped_df")(data , groups)
}

# the functions of srvyr that compute something for each group, and if the groups must have
# only the rows of the domain. mutate() creates a value for every row, so it needs them all.
srvyr_verbs <-
  c(
    summarise.tbl_svy = TRUE ,
    summarise.grouped_svy = TRUE ,
    reframe.tbl_svy = TRUE ,
    reframe.grouped_svy = TRUE ,
    mutate.tbl_svy = FALSE
  )

# the function that called a method of this package, if it is from srvyr, or NULL.
# `frame` is the frame of the caller of the method.
srvyr_function <- function(frame) {
  if (frame == 0) return(NULL)
  f <- sys.function(frame)
  if (environmentName(topenv(environment(f))) == "srvyr") f
}

# is srvyr reading the data to make groups of the domain?
read_by_srvyr_groups <- function(frame) {
  f <- srvyr_function(frame)
  if (is.null(f)) return(FALSE)
  verbs <- mget(names(srvyr_verbs) , asNamespace("srvyr") , ifnotfound = list(NULL))
  is_verb <- function(f) srvyr_verbs[vapply(verbs , identical , NA , f)]

  if (length(is_verb(f)) > 0) return(is_verb(f)[[1]])
  if (!identical(f , get0("group_data.tbl_svy" , asNamespace("srvyr")))) return(FALSE)

  # the groups are the ones of the function that asked for them
  for (i in rev(seq_len(frame)))
    if (length(is_verb(sys.function(i))) > 0) return(is_verb(sys.function(i))[[1]])
  TRUE
}

# unweighted() and cur_svy_wts() read the design with `[[`, and need only the rows of the
# domain. any other function gets the design with every row.
#' @export
`[[.convey.design` <- function(x , i , ...) {
  if (!is.null(srvyr_function(sys.parent()))) x <- x[, , drop = TRUE]
  unclass(x)[[i , ...]]
}


# stop if a relative threshold would use the variable that srvyr creates in summarise().
# srvyr only knows its values in the group, and fills the other rows with zeros.
check_srvyr <- function(design) {
  if (any(design$outside) && "__SRVYR_TEMP_VAR__" %in% names(design$variables))
    stop(
      "a relative threshold needs the incomes of the full sample, but summarise() of the srvyr package gives only the ones of the group. use this function with svyby() or subset(), outside of summarise()."
    )
  invisible(TRUE)
}
