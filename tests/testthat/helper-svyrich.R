# svyrich() warns about the inferential performance of the convex measures ("FGTT2").
# the warning must appear for these measures, and nothing else may give a warning
expect_convex_warning <- function(object , type_measure = "FGTT2") {
  if (type_measure == "FGTT2")
    expect_warning(object , "Brzezinski \\(2014\\) warns" , all = TRUE)
  else
    object
}
