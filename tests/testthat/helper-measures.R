# Checks shared by the tests of the measures.

### all the measures ----------------------------------------------------------

# every function of the package that computes a measure, with its arguments. the variables
# are in the data of helper-designs.R.
#   abs , rich.abs   absolute thresholds of poverty and of richness
measures <- function(abs = 12000 , rich.abs = 25000) {
  m <-
    list(
      arpt = list(svyarpt) ,
      arpr = list(svyarpr) ,
      poormed = list(svypoormed) ,
      rmpg = list(svyrmpg) ,
      rmir = list(svyrmir , age = ~ age , agelim = 50) ,
      gpg = list(svygpg , sex = ~ rb090) ,
      iqalpha = list(svyiqalpha , alpha = 0.3) ,
      isq = list(svyisq , alpha = 0.3) ,
      qsr = list(svyqsr) ,
      gini = list(svygini) ,
      gini.eurostat = list(svygini , estimator = "eurostat") ,
      zenga = list(svyzenga) ,
      zenga.langel = list(svyzenga , estimator = "langel") ,
      lorenz = list(svylorenz , quantiles = c(0.25 , 0.5) , plot = FALSE) ,
      atk = list(svyatk , epsilon = 0.5) ,
      gei = list(svygei , epsilon = 0) ,
      geidec = list(svygeidec , subgroup = ~ ag , epsilon = 1) ,
      jdiv = list(svyjdiv) ,
      jdivdec = list(svyjdivdec , subgroup = ~ ag)
    )
  for (type in c("abs" , "relq" , "relm")) {
    line <- list(type_thresh = type)
    rich <- list(type_thresh = type , percent = 1.3)
    if (type == "abs") {
      line$abs_thresh <- abs
      rich$abs_thresh <- rich.abs
    }
    m[[paste0("fgt." , type)]] <- c(list(svyfgt , g = 1) , line)
    m[[paste0("fgtdec." , type)]] <- c(list(svyfgtdec , g = 2) , line)
    m[[paste0("watts." , type)]] <- c(list(svywatts) , line)
    m[[paste0("wattsdec." , type)]] <- c(list(svywattsdec) , line)
    m[[paste0("rich." , type)]] <- c(list(svyrich , type_measure = "FGTT1" , g = 0.5) , rich)
  }
  # each one as a function of the formula, the design and other arguments
  lapply(m , function(x) {
    force(x)
    function(formula , design , ...)
      do.call(x[[1]] , c(list(formula , quote(design)) , x[-1] , list(...)))
  })
}

# measures of a domain with a threshold that comes from the full sample
is_relative_measure <- function(name) name %in% c("arpr" , "poormed" , "rmpg") | grepl("rel" , name)

### comparisons ---------------------------------------------------------------

# run a call without the warnings that match a pattern. the others are kept.
without_warning <- function(value , pattern)
  withCallingHandlers(value , warning = function(w) {
    if (!is.null(pattern) && grepl(pattern , conditionMessage(w))) invokeRestart("muffleWarning")
  })

# both the estimates and their covariances are equal
expect_same_estimates <- function(a , b , tolerance = 1e-9 , info = NULL) {
  expect_equal(as.vector(coef(a)) , as.vector(coef(b)) , tolerance = tolerance , info = info)
  expect_same_scale(as.vector(vcov(a)) , as.vector(vcov(b)) , tolerance , info)
}

# expect_equal() uses absolute differences when the values are close to zero, as the
# variances of small numbers are. this one divides by the largest value.
expect_same_scale <- function(a , b , tolerance = 1e-9 , info = NULL) {
  size <- max(abs(b) , 0 , na.rm = TRUE)
  if (size == 0) size <- 1
  expect_equal(a / size , b / size , tolerance = tolerance , info = info)
}

expect_finite <- function(x , info = NULL)
  expect_true(all(is.finite(coef(x))) && all(is.finite(vcov(x))) , info = info)

# the confidence intervals contain the estimates
expect_inside_intervals <- function(x) {
  ci <- confint(x)
  expect_true(all(ci[, 1] <= coef(x)))
  expect_true(all(ci[, 2] >= coef(x)))
}

# estimates of a table of svyby(), one row for each domain, in the order of their names.
# databases have no factors, so their domains come in another order.
by_order <- function(x , by) {
  row <- order(as.character(x[[by]]))
  as.vector(outer(row , nrow(x) * (seq_len(length(coef(x)) / nrow(x)) - 1) , "+"))
}
# position of the estimates of one domain
by_domain <- function(x , by , value)
  which(as.character(x[[by]]) == value) + nrow(x) * (seq_len(length(coef(x)) / nrow(x)) - 1)

### checks of one measure -----------------------------------------------------

# Tests of one function, on the eusilc data unless `data` says otherwise.
#
# Four kinds of design are compared: linearized and with replicate weights, each in memory
# and in a database. In each one, the measure is computed for the full sample, for one
# domain with subset(), and for all the domains with svyby(). The checks are:
#   - the estimates are the same in every design, and the standard errors, design effects,
#     covariances and linearized variables are the same in memory and in a database;
#   - a domain has the same results with subset() and with svyby();
#   - the covariances of svyby() are the ones of the influence functions, or of the
#     replicates, of the domains;
#   - the standard errors of linearized designs are close to the ones of the replicates.
#
#   fun , args    the function and its arguments
#   by            the variable that defines the domains
#   domain        the domain computed with subset()
#   keep          condition on the data for the rows to use in all the tests
#   keep.by       condition for the rows to use in the domains only
#   tolerance     largest differences between linearized and replicate designs:
#                   cv , se         full sample, as a proportion of the estimate
#                   cv.by , se.by   domains, as a proportion of the largest estimate
#                   cv.domain       the domain, in the scale of the coefficient of variation
#                   cv.domains      the same, for all the domains
#   compared      number of domains used in cv.by. the last ones can have few people.
#   linearized    does the method of replicate designs return the linearized variable?
#   deff          does the function compute design effects?
#   expected.warning   pattern of a warning that the function always gives
check_measure <-
  function(fun ,
           args = list() ,
           formula = ~ eqincome ,
           by = "hsize" ,
           domain = 1 ,
           keep = NULL ,
           keep.by = NULL ,
           data = "eusilc" ,
           tolerance = list() ,
           compared = Inf ,
           linearized = TRUE ,
           deff = TRUE ,
           expected.warning = NULL) {
    name <- deparse(substitute(fun))
    # the calls of the tests do not show the warning
    measure <- fun
    fun <- function(...) without_warning(measure(...) , expected.warning)
    label <-
      paste0(name , if (length(args) > 0) " " , paste(names(args) , vapply(args , function(a) paste(format(a) , collapse = "") , "") , sep = " = " , collapse = ", "))

    select <- function(design , condition)
      if (is.null(condition)) design else eval(bquote(subset(design , .(condition))))
    in.domain <- bquote(.(as.name(by)) == .(domain))
    by.formula <- stats::reformulate(by)

    # results of one design
    results <- function(design) {
      design <- select(design , keep)
      domains <- select(design , keep.by)
      full.args <- c(args , list(linearized = TRUE) , if (deff) list(deff = TRUE))
      if (!has_replicates(design)) full.args$influence <- TRUE
      by.args <- c(args , if (deff) list(deff = TRUE))
      list(
        full = do.call(fun , c(list(formula , quote(design)) , full.args)) ,
        domain = {
          one <- select(domains , in.domain)
          do.call(fun , c(list(formula , quote(one)) , full.args))
        } ,
        by = do.call(svyby , c(list(formula , by.formula , quote(domains) , fun , covmat = TRUE) , by.args))
      )
    }

    lin <- results(linearized_design(data))
    rep <- results(replicate_design(data))
    size <- length(coef(lin$full))
    # position of the domain in the tables of svyby()
    at <- by_domain(lin$by , by , domain)

    test_that(paste(label , "- linearized and replicate designs") , {
      for (x in c(lin , rep)) {
        expect_true(is.numeric(coef(x)))
        expect_false(anyNA(coef(x)))
        expect_false(anyNA(as.matrix(SE(x))))
        expect_inside_intervals(x)
      }
      # one estimate or several
      expect_true(if (size == 1) is.matrix(SE(lin$full)) else is.numeric(SE(lin$full)))
      expect_true(is.numeric(SE(rep$full)))
      for (x in list(lin$by , rep$by))
        expect_true(if (size == 1) is.numeric(SE(x)) else is.data.frame(SE(x)))

      # same estimates
      for (k in names(lin)) expect_equal(coef(lin[[k]]) , coef(rep[[k]]))

      # close standard errors
      largest <- function(x) max(abs(unlist(x)) , na.rm = TRUE)
      if (!is.null(tolerance[["cv"]]))
        expect_lte(largest(cv(lin$full) - cv(rep$full)) , max(coef(lin$full)) * tolerance[["cv"]])
      if (!is.null(tolerance[["se"]]))
        expect_lte(largest(SE(lin$full) - SE(rep$full)) , max(coef(lin$full)) * tolerance[["se"]])
      if (!is.null(tolerance[["cv.by"]])) {
        positive <- which(coef(lin$by) > 0)
        positive <- positive[positive <= compared]
        cv_of <- function(x) sqrt(diag(vcov(x)))[positive] / coef(x)[positive]
        expect_lte(largest(cv_of(lin$by) - cv_of(rep$by)) , max(coef(lin$by)) * tolerance[["cv.by"]])
      }
      if (!is.null(tolerance[["se.by"]]))
        expect_lte(largest(SE(lin$by) - SE(rep$by)) , max(coef(lin$by)) * tolerance[["se.by"]])
      cv_domain <- function(x) sqrt(diag(as.matrix(vcov(x)))) / coef(x)
      expect_lte(largest(cv_domain(lin$domain) - cv_domain(rep$by)[at]) , tolerance[["cv.domain"]])

      if (!is.null(tolerance[["cv.domains"]]))
        expect_lte(largest(cv_domain(lin$by) - cv_domain(rep$by)) , tolerance[["cv.domains"]])

      # same linearized variables
      if (linearized)
        for (k in c("full" , "domain")) {
          expect_equal(attr(lin[[k]] , "linearized") , attr(rep[[k]] , "linearized"))
          expect_equal(attr(lin[[k]] , "index") , attr(rep[[k]] , "index"))
        }
    })

    test_that(paste(label , "- subset() and svyby()") , {
      for (x in list(lin , rep)) {
        expect_equal(as.vector(coef(x$domain)) , as.vector(coef(x$by))[at])
        expect_same_scale(unname(as.matrix(vcov(x$domain))) , unname(vcov(x$by)[at , at , drop = FALSE]))
        if (deff) {
          # a vector, or a matrix with the design effects in the diagonal
          one <- as.matrix(deff(x$domain))
          if (nrow(one) == ncol(one)) one <- diag(one)
          all <- as.matrix(deff(x$by))
          expect_equal(as.numeric(one) , as.numeric(all[as.character(x$by[[by]]) == domain ,]))
        }
      }
    })

    test_that(paste(label , "- covariances of svyby()") , {
      for (design in list(linearized_design(data) , replicate_design(data))) {
        x <- if (has_replicates(design)) rep else lin
        domains <- select(select(design , keep) , keep.by)
        without <- do.call(svyby , c(list(formula , by.formula , quote(domains) , fun) , args))
        expect_equal(coef(without) , coef(x$by))
        expect_equal(as.vector(as.matrix(SE(without))) , as.vector(as.matrix(SE(x$by))))
        # survey warns that vcov() has only the variances if covmat = FALSE
        expect_warning(v <- vcov(without))
        expect_same_scale(as.vector(diag(v)) , as.vector(diag(vcov(x$by))))

        # two domains, by hand
        values <- unique(as.character(x$by[[by]]))
        values <- c(as.character(domain) , setdiff(values , as.character(domain))[1])
        parts <- lapply(values , function(z) {
          if (is.numeric(domain)) z <- as.numeric(z)
          one <- select(domains , bquote(.(as.name(by)) == .(z)))
          a <- c(list(formula , quote(one)) , args)
          if (has_replicates(design)) do.call(fun , c(a , return.replicates = TRUE))$replicates
          else attr(do.call(fun , c(a , influence = TRUE)) , "influence")
        })
        both <- do.call(cbind , lapply(parts , as.matrix))
        i <- unlist(lapply(values , function(z) by_domain(x$by , by , z)))
        hand <-
          if (has_replicates(design))
            svrVar(both , design$scale , design$rscales , mse = design$mse , coef = coef(x$by)[i])
          else
            svyrecvar(both , design$cluster , design$strata , design$fpc , postStrata = design$postStrata)
        expect_same_scale(unname(vcov(x$by)[i , i]) , matrix(as.vector(hand) , length(i)))
      }
    })

    test_that(paste(label , "- database-backed designs") , {
      skip_if_not_installed("DBI")
      skip_if_not_installed("RSQLite")
      db <- with_database(data , function(linearized , replicates) list(results(linearized) , results(replicates)))
      for (i in 1:2) {
        x <- list(lin , rep)[[i]]
        y <- db[[i]]
        for (k in c("full" , "domain")) {
          expect_equal(coef(x[[k]]) , coef(y[[k]]))
          expect_equal(SE(x[[k]]) , SE(y[[k]]))
          expect_same_scale(as.vector(vcov(x[[k]])) , as.vector(vcov(y[[k]])))
          if (deff) expect_equal(deff(x[[k]]) , deff(y[[k]]))
          for (a in c("linearized" , "influence" , "index"))
            expect_equal(attr(x[[k]] , a) , attr(y[[k]] , a))
        }
        o <- by_order(x$by , by)
        p <- by_order(y$by , by)
        expect_equal(coef(x$by)[o] , coef(y$by)[p])
        expect_same_scale(unname(vcov(x$by)[o , o]) , unname(vcov(y$by)[p , p]))
        if (deff)
          expect_equal(as.vector(as.matrix(deff(x$by)))[o] , as.vector(as.matrix(deff(y$by)))[p])
        # a domain of the database, with subset() and with svyby()
        q <- by_domain(y$by , by , domain)
        expect_equal(as.vector(coef(y$domain)) , as.vector(coef(y$by))[q])
        expect_same_scale(unname(as.matrix(vcov(y$domain))) , unname(vcov(y$by)[q , q , drop = FALSE]))
      }
    })
    invisible(list(linearized = lin , replicates = rep))
  }

# one estimate of a decomposition, against the function that computes it alone
#   x          result of check_measure()
#   fun , args the function
#   position   the estimate: 1 is the total
check_total <- function(x , fun , args = list() , keep , by = "hsize" , position = 1) {
  name <- deparse(substitute(fun))
  label <- paste0(name , if (length(args) > 0) " " , paste(names(args) , args , sep = " = " , collapse = ", "))
  test_that(paste("estimate" , position , "of the decomposition and" , label) , {
    for (k in names(x)) {
      design <- if (k == "linearized") linearized_design() else replicate_design()
      design <- eval(bquote(subset(design , .(keep))))
      a <- do.call(fun , c(list(~ eqincome , quote(design) , linearized = TRUE) , args))
      full <- x[[k]]$full
      expect_equal(coef(full)[[position]] , coef(a)[[1]])
      expect_equal(SE(full)[[position]] , SE(a)[[1]])
      expect_equal(as.numeric(attr(full , "linearized")[, position]) , as.numeric(attr(a , "linearized")))

      b <- do.call(svyby , c(list(~ eqincome , stats::reformulate(by) , quote(design) , fun) , args))
      table <- x[[k]]$by
      at <- nrow(table) * (position - 1) + seq_len(nrow(table))
      expect_equal(as.numeric(coef(table)[at]) , as.numeric(coef(b)))
      expect_equal(sqrt(diag(vcov(table)))[at] , as.numeric(SE(b)) , check.attributes = FALSE)
    }
  })
}

# estimates and standard errors of a design without weights are not missing
expect_unweighted <- function(fun , ... , formula = ~ api00) {
  x <- fun(formula , unweighted_design() , ...)
  expect_false(anyNA(coef(x)))
  expect_false(anyNA(SE(x)))
}

### comparison with vardpoor --------------------------------------------------

# estimates and standard errors of a function of vardpoor, for the full sample and for the
# domains of hsize. the variance estimator is the one of survey in both packages, so the
# standard errors only differ if the linearized variables do.
vardpoor_results <- function(fun , ...) {
  x <- eusilc_data()
  design <- linearized_design()
  dati <- data.frame(IDd = seq(10000 , length.out = nrow(x)) , x)
  se <- function(lin)
    sqrt(as.vector(svyrecvar(lin / design$prob , design$cluster , design$strata , design$fpc , postStrata = design$postStrata)))
  run <- function(Dom)
    fun(Y = "eqincome" , id = "IDd" , weight = "rb050" , Dom = Dom , dataset = dati , ...)
  full <- run(NULL)
  by <- run("hsize")
  value <- as.data.frame(by$value)
  list(
    coef = as.numeric(unlist(full$value))[1] ,
    se = se(as.data.frame(full$lin)[[2]]) ,
    coef.by = as.numeric(value[[2]]) ,
    se.by = vapply(as.data.frame(by$lin)[-1] , se , 0 , USE.NAMES = FALSE)
  )
}
