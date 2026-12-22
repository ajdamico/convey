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
