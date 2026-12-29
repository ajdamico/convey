# warnings of what was not matched with a published result
skip_on_cran()

experimental_warnings <- function(expr) {
  messages <- character(0)
  withCallingHandlers(
    expr ,
    convey_experimental = function(w) {
      messages <<- c(messages , conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  messages
}

test_that("the functions give no warning with the default options" , {
  functions <- c(one_number(quiet = FALSE) , decompositions(quiet = FALSE))
  for (d in small_ready())
    for (name in names(functions))
      expect_length(experimental_warnings(functions[[name]](~ y1 , d)) , 0)
})

test_that("the experimental values of the arguments give a warning" , {
  for (d in small_ready()) {
    expect_match(experimental_warnings(svyarpr(~ y1 , d , strict = TRUE)) , "strict = TRUE")
    expect_match(experimental_warnings(svyarpr(~ y1 , d , bandwidth = "robust")) , 'bandwidth = "robust"')
    expect_match(experimental_warnings(svyiqalpha(~ y1 , d , alpha = 0.5 , bandwidth = 500)) , "bandwidth = 500")
    expect_length(experimental_warnings(svyarpr(~ y1 , d , bandwidth = "N" , strict = FALSE)) , 0)
    # several in one call
    messages <- experimental_warnings(svywatts(~ y1 , d , type_thresh = "relq" , strict = TRUE , bandwidth = "n"))
    expect_length(messages , 1)
    expect_match(messages , 'strict = TRUE, bandwidth = "n"' , fixed = TRUE)
    # the robust rule was matched in svyrich
    rich <- function(b) svyrich(~ y1 , d , type_measure = "Cha" , g = 1 , type_thresh = "relq" , bandwidth = b)
    expect_length(experimental_warnings(rich("robust")) , 0)
    expect_length(experimental_warnings(rich("n")) , 1)
  }
})

test_that("svyby() gives each warning once" , {
  for (d in small_ready())
    for (covmat in c(FALSE , TRUE)) {
      expect_length(experimental_warnings(svyby(~ y1 , ~ ag , d , svywatts , abs_thresh = 11000 , strict = TRUE , covmat = covmat)) , 1)
      for (estimator in c("osier" , "eurostat"))
        expect_length(experimental_warnings(svyby(~ y1 , ~ ag , d , svygini , estimator = estimator , covmat = covmat)) , 0)
    }
  # other warnings are not hidden
  noisy <- function(...) {
    warning("another warning")
    svywatts(...)
  }
  d <- small_ready()$linearized
  others <- 0
  withCallingHandlers(
    svyby(~ y1 , ~ ag , d , noisy , abs_thresh = 11000 , strict = TRUE) ,
    warning = function(w) {
      if (!inherits(w , "convey_experimental")) others <<- others + 1
      invokeRestart("muffleWarning")
    }
  )
  expect_equal(others , 2)
})

test_that("the warning does not change the results, and can be hidden" , {
  d <- small_ready()$linearized
  expect_no_warning(a <- suppressWarnings(svyfgt(~ y1 , d , g = 0 , abs_thresh = 11000 , strict = TRUE) , classes = "convey_experimental"))
  b <- svymean(~ I(1 * (y1 < 11000)) , d)
  expect_equal(coef(a)[[1]] , coef(b)[[1]])
  expect_equal(as.numeric(SE(a)) , as.numeric(SE(b)))
  expect_warning(svyfgt(~ y1 , d , g = 0 , abs_thresh = 11000 , strict = TRUE) , class = "convey_experimental")
})

test_that("database-backed designs give one warning" , {
  skip_if_not_installed("RSQLite")
  file <- tempfile()
  conn <- DBI::dbConnect(RSQLite::SQLite() , file)
  DBI::dbWriteTable(conn , "x" , small_sample())
  d <- convey_prep(svydesign(ids = ~ rb030 , strata = ~ db040 , weights = ~ rb050 , data = "x" , dbname = file , dbtype = "SQLite"))
  expect_length(experimental_warnings(svywatts(~ y1 , d , abs_thresh = 11000 , strict = TRUE)) , 1)
  expect_length(experimental_warnings(svyby(~ y1 , ~ ag , d , svywatts , abs_thresh = 11000 , strict = TRUE)) , 1)
  DBI::dbDisconnect(d$db$connection)
  DBI::dbDisconnect(conn)
  unlink(file)
})
