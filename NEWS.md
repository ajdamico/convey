# convey 1.3.0

The numbers in parentheses are the items of the revision plan of the package. The defaults of the new arguments keep the previous results, except for the bandwidth of `svyrich()` and where the section "Corrected results" says otherwise.

## New

* `convey_prep()` is required only by the measures with a threshold estimated from the full sample: `svyarpt()`, `svyarpr()`, `svypoormed()`, `svyrmpg()`, and the poverty and richness measures with `type_thresh = "relq"` or `"relm"`. All other measures, including the ones with an absolute threshold, work on any design. The error message says why the function is needed (item 10).
* `formula` accepts several variables, such as `~ y1 + y2`. The result has the covariances between the estimates, so `svycontrast()` gives the standard error of a difference, such as the one between two Gini coefficients. The decompositions and `svylorenz()` still accept only one variable, and say so in the error (item 11).
* `return.if`, in all measures, chooses the scale of the linearized variables that are returned: `"linearized"`, `"influence"`, `"hampel"` (the influence function) or `"rif"` (the recentered influence function, for regressions). The arguments `linearized` and `influence` still work, with the same meaning (item 12).
* `strict = TRUE`, in the poverty measures, counts as poor only the people with incomes below the threshold. The default still includes the people with incomes equal to it (item 14).
* `bandwidth`, in the measures that estimate a density, accepts the rules `"N"`, which uses the population size and is the default of all functions except `svyrich()`, `"n"`, which uses the sample size, and `"robust"`, which also uses the interquartile range, or a number. With a heavy upper tail, the first two can give standard errors that are much too large in linearized designs. `h_fun()` has the argument `rule` for the same choice (item 15).
* `svyby()` with `thresh = TRUE` returns the threshold in the attribute `thresh` (item 16).
* `svyzenga()` has the argument `estimator`. The default, `"barabesi"`, is the estimator of the previous versions, by Barabesi, Diana and Perri (2016). `"langel"` is the one of Langel and Tillé (2012), which does not depend on the order of people with the same income, and is zero if all incomes are equal (item 27).
* In replicate-weighted designs, all measures return the linearized variables with `linearized = TRUE` or `return.if`. Some ignored the argument (item 12).

## Corrected results

* Standard errors of `svyrich()` in linearized designs, with `type_thresh = "relq"`, and with `type_thresh = "relm"` for the headcount (`type_measure = "FGTT1"`, `g = 0`). The default bandwidth is now `"robust"`, and it was `"N"`, which gives standard errors that are too large when the incomes have a very heavy upper tail. With the new default, the function reproduces the rejection rates of Brzezinski (2014, Table 2) in samples of 1,000 and 5,000 people, for the three distributions of the paper. The estimates do not change. `bandwidth = "N"` gives the previous standard errors (item 28).
* The last component of `svyfgtdec()`, the inequality of the poverty gaps, in replicate-weighted designs with incomes equal to the threshold. It left these people out, while the other components counted them as poor. The estimate and its standard error were smaller than the right ones, and the components did not add up. Linearized designs were right (item 26).
* The linearized variables of `svyrmir()` and `svyrmpg()` in replicate-weighted designs have one row for each row of the design.

## Documentation

* The help pages of the decompositions (`svyfgtdec()`, `svywattsdec()`, `svygeidec()`, `svyjdivdec()`), and of `svywatts()`, `svyjdiv()` and `svyisq()`, say how the estimates and the standard errors were verified, and which ones have no published value to compare with.
* The options that were not matched with a published result are experimental: the argument `strict`, and the options of `bandwidth` other than `"N"` (except `"robust"` in `svyrich()`, which reproduces Table 2 of Brzezinski, 2014). Each call that uses one of them gives a warning of class `convey_experimental`; `suppressWarnings(..., classes = "convey_experimental")` hides it.
* Three vignettes: one on domains, one on large surveys, and one that compares the two estimators of the Zenga index by simulation.
* The help page of each measure has the formulas of the estimator and of its linearized variable, and says how people with incomes equal to the threshold are treated. The one of `svygini()` says how tied incomes enter the linearized variable (item 13). The new help page `linearized_variables` has what the measures have in common.

## Tests

* New test files for the new arguments. No existing test was changed.

# convey 1.2.1

* `[` never drops rows from a design prepared with `convey_prep()`. As `subset()`, it sets to zero the weights of the rows outside the domain, now also in replicate-weighted designs. Version 1.2.0 dropped the rows of these designs, so functions with a relative poverty or richness threshold stopped with an error. This also happened with `subset()` on multiply imputed designs, such as the ones of the Survey of Consumer Finances, because the `subset()` of the `survey` package uses `[` on each imputation.
* The estimators of the `survey` package, such as `svymean()`, `svyvar()` and `svyglm()`, give on a domain the same results as without `convey_prep()`. In version 1.2.0, the domains made with `subset()` changed the AIC of `svyglm()` and, in replicate-weighted designs, the design effects and the results of `svyvar()`, because these functions count the rows with a weight of zero. The new help page `?convey_and_survey` explains how the two packages work together.
* `[` has a new use for the argument `drop`. With `drop = TRUE`, it returns the domain as a design of the `survey` package, without `convey_prep()`, such as in `design[, , drop = TRUE]`. The default is now `FALSE`; before, the argument was not used.
* `[` stops with an error if a row is selected more than once, because a domain cannot repeat rows.
* `filter()` of the `srvyr` package works on designs prepared with `convey_prep()`, and gives the same results as `subset()`. In version 1.2.0, the functions of convey stopped with an error after it. In `summarise()`, `n()` and `unweighted(n())` count the rows of the domain; in version 1.2.0, `unweighted(n())` counted the full sample in every group of linearized designs, without a warning.
* The measures with a relative poverty or richness threshold stop with an error when they are called inside `summarise()` of the `srvyr` package on a domain or group, because it only gives the incomes of the group. Version 1.2.0 returned a wrong result, without a warning, in linearized designs. Use `svyby()`.

# convey 1.2.0

The numbers in parentheses are the items of the revision plan of the package.

## New

* `abs_thresh` accepts a variable of the design, such as `abs_thresh = ~ z`, in `svyfgt()`, `svyfgtdec()`, `svywatts()`, `svywattsdec()` and `svyrich()`. Each person has the poverty or richness threshold of the row, also in domains and in database-backed designs. A numeric vector is still accepted, and must have one value for each row of the design. With `na.rm = TRUE`, rows with a missing threshold are dropped (item 8).

## Corrected results

* `svygpg()` finds men and women by the labels of `sex`, and stops with an error if they are not 'male' and 'female'. Before, it took the first level as women, so it returned a wrong gap, without a warning, when "male" was the first level, as in the `eusilc` data of the `laeken` package (item 20).
* Standard errors of `svyfgt()`, `svyfgtdec()` and `svywattsdec()` in linearized designs, with a relative threshold and incomes exactly at the threshold, which happens with rounded incomes. The ones of the poverty rate, and of the measures that use it, were missing, and so were the design effects of the poverty rate in replicate-weighted designs (item 6).
* Standard errors of `svyarpt()` in replicate-weighted designs when `percent` is not 0.6, because the replicates always used 0.6 (item 22).
* Standard errors of `svyfgtdec()` in replicate-weighted designs with a relative threshold, which left out the variability of the threshold. They are now the ones of `svyfgt()` (item 23).
* Standard errors of `svyrich()` with `type_measure = "FGTT1"`, `g = 0` and a relative threshold in linearized designs, which left out the variability of the threshold. They are now the ones of `svyfgt()` with `g = 0` at the same threshold (item 25).
* Linearized variables and design effects of `svyfgt()` and `svyrich()` in replicate-weighted designs with `type_thresh = "relq"`, which used the density of the incomes at the threshold and not at the quantile. The standard errors do not change (item 24). The ones of `svyrich()` with `type_measure = "FGTT1"` and `g = 0` also change with `type_thresh = "relm"` (item 25).

Except for `svygpg()`, no estimate changes. No other standard error changes. In replicate-weighted designs, the design effect of `svylorenz()` at the quantile 1, where the curve is always 1, is `NaN`, as it is at the quantile 0. It was the ratio of a rounding error to zero.

## Speed

* With replicate weights, the incomes are sorted once, and not in each replicate, in `svygini()`, `svyzenga()`, `svylorenz()`, `svypoormed()` and `svyrmpg()` (items 3 and 4).
* With replicate weights, the logarithms and powers of the incomes are computed once, and not in each replicate, in `svygei()`, `svygeidec()`, `svyatk()`, `svyjdiv()` and `svyjdivdec()`.
* The poverty and richness measures compute the gap only for the people below or above the threshold, in `svyfgt()`, `svyfgtdec()`, `svywatts()`, `svywattsdec()` and `svyrich()`.

# convey 1.1.0

The numbers in parentheses are the items of the revision plan of the package.

## Designs and domains

* `convey_prep()` no longer stores a copy of the design inside the design. It stores the weights of the full sample in `full_weights`, and a domain is now defined by its weights: `subset()` keeps every row, and sets to zero the weights of the rows outside the domain. The objects are smaller, and the estimates in domains and with replicate weights are faster (items 3, 5 and 10).
* `convey_prep()` must be run right after the design is created or, if the weights are calibrated with `postStratify()`, `calibrate()` or `rake()`, right after the calibration. The functions now stop with an error if the weights were changed after `convey_prep()`. Before, the poverty thresholds came from the weights before the calibration, without a warning (item 10).
* Replicate-weighted designs with the weights given as a data frame, such as `svrepdesign( weights = data[ "w" ] , ... )`, need `convey_prep()` before any function, and the functions stop with an error without it. Before, the standard errors were missing, and the poverty measures failed even after `convey_prep()` (item 10).
* `convey_prep()` converts designs with `combined.weights = TRUE` to `combined.weights = FALSE`. The results are the same (item 10).
* In replicate-weighted designs, `[` drops the rows, as in the `survey` package. Functions that need the full sample, such as those with a relative poverty threshold, stop with an error on such a domain: use `subset()` or `svyby()` (item 10).
* `update()` on a domain no longer changes a relative poverty threshold, and the design no longer grows on each call. The `update` method of the package was removed, because the one of the `survey` package now works (item 9).
* The attribute `full_design` is now a small list with the replicate weights of the design and their scales, and not a copy of the design (item 10).

## Covariances between domains

* `svyby()` with `covmat = TRUE` works for all functions, in linearized and in replicate-weighted designs, also with relative poverty thresholds. The covariances can be used with `svycontrast()` (item 7).
* All functions return the influence functions of linearized designs with `influence = TRUE`, the linearized variables with `linearized = TRUE`, and, for replicate-weighted designs, the replicates with `return.replicates = TRUE`. The exception is `linearized` for `svyarpt`, `svyarpr`, `svypoormed`, `svyrmpg`, `svyrmir`, `svygpg` and `svyiqalpha`, which is only for linearized designs. The linearized variables have one value for each row of the design (item 7).
* In linearized designs, `linearized`, `influence` and `index` now cover all the rows of the full sample, with zeros outside the domain, and not only the rows of the domain. Code that fills one vector with the influence functions of several domains by their `index` must add them, because each one now has all the rows. Better, use `svyby()` with `covmat = TRUE`, which gives the covariances directly (item 7).

## Corrected results

* Standard errors with `na.rm = TRUE`, when there are missing incomes, of `svypoormed`, `svyrmpg`, and of `svyfgt`, `svyfgtdec`, `svywatts`, `svywattsdec` and `svyrich` with `type_thresh = "relq"`, in linearized designs (item 21).
* Standard errors of `svyrmir` in calibrated and post-stratified designs, which were too small (item 21).
* Standard errors of `svyrich`, `svyfgt`, `svyfgtdec`, `svywatts` and `svywattsdec` with an absolute threshold, in a domain without missing incomes of a linearized design that has them, such as `subset( design , !is.na( income ) )` without `na.rm = TRUE`. They were missing or, without a warning, wrong (item 10).
* `svywattsdec` returns the poverty threshold with `thresh = TRUE`. Before, it ignored the argument.
* `abs_thresh` with one value for each row of the design works in domains (item 8).
* The covariance terms of the design effect of `svylorenz`. The design effects do not change.

## Names

* With replicate-weighted designs, the columns of `svyby()` have the same names for all functions: the name of the variable follows `se` (`svyrich` and `svywatts` changed) and `DEff` (`svyfgt`, `svyrich` and `svywatts` changed). The design effects of `svylorenz` have the names of the quantiles, also in linearized designs.
* The replicate version of `svyfgtdec` has the class `cvystat`, as the other functions do.
