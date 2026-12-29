# convey 2.1.2

## Coming from version 1.0.1

Version 1.0.1 is the one before this on CRAN. These are the main changes in results since then. The sections of each version have the details.

* `svygpg()` gave a wrong gap if "male" was the first level of `sex`, as in the `eusilc` data.
* Standard errors that were wrong:
    * with `na.rm = TRUE` and missing incomes, in the linearized designs of the measures with a threshold relative to a quantile;
    * with an absolute threshold, in some domains of linearized designs with missing incomes;
    * with `abs_thresh` given as one value for each row, in replicate-weighted designs and in domains;
    * with a relative threshold, in the replicate-weighted designs of `svyfgtdec()`;
    * in calibrated designs, in `svyrmir()`;
    * in designs with joint inclusion probabilities, in all the measures.
* Standard errors of `svyrich()` in linearized designs with a relative threshold: the default bandwidth is another one. Use `bandwidth = "N"` for the one of version 1.0.1.
* `svyrmir()` stops in replicate-weighted designs if one of the two age groups is empty.
* `convey_prep()` must be run right after the design is created or, if the weights are calibrated, right after the calibration.
* The multidimensional measures, `svyafc()` and `svyafcdec()`, are new.

## Changes in results since version 2.1.1

This version corrects results in special cases. Estimates change only:

* if people have an income equal to a relative threshold that the computer had rounded down or up;
* if all the poor people of a domain have incomes of zero;
* in `svygini()`, if a calibration gave negative weights;
* in `svygei()` and `svygeidec()`, if `epsilon` is almost 0 or almost 1, but not equal;
* in `svyzenga()`, if nobody is in the domain or, with `estimator = "langel"`, if some incomes are almost zero;
* in `svyafc()` and `svyafcdec()`, if `count_fun` has a step, or if `k` is almost 0, but not equal;
* in `svywattsdec()` with replicate-weighted designs, if the threshold is not the same for everyone;
* in the decompositions by group, if the groups are crossed, as in `~ region:sex`;
* if an income is infinite, or if nobody is in the domain.

Some calls that gave results without a meaning now stop, such as `alpha = 20` or a poverty gap with a negative threshold.

In these cases the standard errors change too. They also change in the replicate-weighted designs of the decompositions: in `svygeidec()` and `svyjdivdec()`, if some replicates have nobody from a group, and in `svyfgtdec()` and `svywattsdec()`, if some replicates have no poor people. They change in domains, if a stratum has only one cluster, depending on the options of the `survey` package for these strata. They change in all the measures in designs with joint inclusion probabilities. They change in `svyfgtdec()` if `g` is not an integer, in `svygpg()` with several variables, if some replicates cannot be computed, in `svyzenga()`, if some replicates have nobody from the domain, in `svyjdiv()`, with negative weights, and in designs without `convey_prep()`, if rows with a sampling weight of zero have replicate weights.

## New

* `svyfgtdec()` and `svywattsdec()` have the argument `deff`, which gives the design effects of the components, as the other decompositions have. Before, the first stopped with `deff = TRUE`, and the second ignored it. It is the last argument, so calls that give the others by their position do not change.

## Corrections

* In `svyfgtdec()` and `svywattsdec()` with replicate-weighted designs, `return.replicates` is again the argument after `thresh`, as in version 1.0.1. Since version 1.1.0, `linearized` was there, so a call that gave `return.replicates` by its position returned the linearized variables and not the replicates.
* `svyatk()` works with values of `epsilon` close to 1, such as 0.99. Before, the estimate was `NaN`, without a message. The other results are the same, up to rounding.
* `svyatk()` stops if `epsilon` is not one positive number, also if it is given by its position or with a shorter name. Before, `svyatk(~ y , design , -1)` returned a negative index.
* People with an income equal to a relative threshold are now always counted as poor and, with `strict = TRUE`, never. They are never rich. The threshold was the product of `percent` and the median or the mean, which the computer can store as a slightly smaller or larger number. With a median of 23,000 and `percent = 0.7`, the people with an income of 16,100 were left out. With a median of 100 and `percent = 0.55`, the ones with an income of 55 were counted also with `strict = TRUE`. This affects all the functions with relative thresholds, including `svyafc()`. With the default, `percent = 0.6`, it does not happen with medians that are multiples of 100, up to 50,000, but it can happen with incomes in cents.
* `svypoormed()` and `svyrmpg()` give the same estimate in the two kinds of design if all the poor people of the domain have incomes of zero: a median of 0 and a gap of 1. Before, linearized designs gave `NA`, and a warning that there were no poor people. The standard error of linearized designs is still missing, and the warning says why.
* `svygpg()` with several variables and replicate weights leaves out, for each standard error, only the replicates that cannot be computed for that variable. Before, it left out the ones of any variable, so the standard error of one depended on the others.
* `svyqsr()` stops if `alpha1` and `alpha2` are not between 0 and 1, or if `alpha1` is larger than `alpha2`. Before, it checked an argument `alpha` that does not exist, and `alpha1 = 0.9` divided the income of the richest 10% by the one of the poorest 90%.
* `svyrich()` with `type_measure = "FGTT1"`, a relative threshold and `g` between 0 and 0.5 gives a warning in linearized designs: one person with an income just above the threshold can make the standard error much too large. The results do not change.
* `svyrich()` with `type_measure = "Cha"` does not accept `g = 0`, for which the result was always zero.
* `svygei()` and `svygeidec()` work with values of `epsilon` that are almost 0 or almost 1. Before, the results were wrong, without a message: the fourth value of `seq(-0.3, 0.3, by = 0.1)`, which is 5.6e-17 and not 0, gave an index of -4. With `epsilon = 1 + 1e-8`, the estimate looked right, but the standard error was more than twice too large. The two functions stop if `epsilon` is not one number, and large values of it do not overflow so soon.
* `svygini()` counts the people with negative weights, which a calibration without bounds can give, as `svyatk()` and `svygei()` do. Before, it left them out. `svyjdiv()` left them out of the standard error only.
* `svylorenz()` does not stop if one of the `quantiles` is at the exact share of a person, which can happen with equal weights, depending on their value. Before, it stopped with "replacement has length zero" in some of these designs.
* Other arguments of `svylorenz()` for the graph, such as `cex = 0.5`, do not draw a horizontal line anymore. Before, the line was at the height of their value, or there was a warning if they were text. The function also stops if `quantiles` are not between 0 and 1, and the error about `xlim`, `ylim` and `col` is shown.
* `svyzenga()` returns `NA` if nobody is in the domain. Before, `estimator = "barabesi"`, the default, returned 1, with a standard error of 0. In the same way, it took an index of 1 for the replicates with nobody from the domain, and now the standard error is missing if there are any, as in the other measures.
* `svyzenga()` with `estimator = "langel"` is right also if some incomes are positive but almost zero, such as 1e-12.
* In designs without `convey_prep()`, the replicates of all the measures use the rows that have replicate weights and a sampling weight of zero, as in the `survey` package. Before, the measures with an absolute threshold, `svyiqalpha()`, `svyisq()`, `svyqsr()`, `svygpg()`, `svyrmir()` left them out, and the components of `svygeidec()` and `svyjdivdec()` did not count them in the groups. `convey_prep()` still sets these replicate weights to zero, with a warning.
* `svygeidec()` and `svyjdivdec()` give the right standard errors in replicate-weighted designs if some replicates have nobody from a group, which is common with small groups. The group now adds nothing to the inequality between groups of these replicates. Before, `svygeidec()` gave missing standard errors for all the components, and `svyjdivdec()` left these replicates out without correcting the scale of the variance, so all its standard errors were too small, also the one of the total. In an example with a group of one person, it was 20% too small. Both problems were in version 1.0.1.
* `svyjdivdec()` with missing incomes and `na.rm = FALSE` has missing standard errors, as the other decompositions, and not only missing estimates. In an empty domain, `svygeidec()` and `svyjdivdec()` return `NA` for the three components. Before, replicate-weighted designs stopped with an error, and the inequality within groups was 0 in linearized designs.
* `svyfgtdec()` and `svywattsdec()` in replicate-weighted designs give the standard errors of the poverty measures also if nobody is poor in some replicates. Only the ones of the components that are divided by the poverty rate are missing. Before, all of them were.
* `svyfgtdec()` with a `g` that is not an integer, such as 2.5, gives all the standard errors. Before, the ones of the FGT index and of the inequality among the poor were missing in linearized designs.
* `svyafc()` and `svyafcdec()` find who is at the step of a `count_fun`, such as `function(c) c >= 1/3`. Before, the count was a sum of rounded shares, which could be slightly below the step: with weights of 0.1, 0.1 and 0.6, `function(c) c >= 1` gave an index of 0. The help page says for which weights this works.
* `svyafc()` and `svyafcdec()` with a `k` above 0 but almost 0, such as 1e-10, count as poor the people with any deprivation, as with `k = 0`. Before, everyone was poor.
* `svyfgt()`, `svyfgtdec()` and `svyrich()` accept `g` and `type_measure` by their position. Before, they stopped with an error that asked for them. An unknown `type_thresh` given by position is an error in these functions, in `svywatts()` and in `svywattsdec()`.
* `coef()` returns only the estimates and their names for the results of `svygeidec()` and `svyjdivdec()`, and for the ones with `thresh = TRUE`. The results of `svyfgtdec()` in linearized designs do not have the class `svrepstat` anymore.
* In domains, the measures that depend only on people in the domain treat the strata with only one cluster as `svymean()` does, with the options `survey.lonely.psu` and `survey.adjust.domain.lonely` of the `survey` package. Since version 1.1.0, they used all the strata: with the default option, `svygini()`, `svyqsr()` and most of the measures stopped if the full sample had one of these strata, even outside the domain, and in version 1.0.1 they did not. `svyfgt()` and `svywatts()` with an absolute threshold also stopped in version 1.0.1, and do not anymore. The measures with a relative threshold still use all the strata, as the threshold does.
* The standard errors of all the measures use the joint inclusion probabilities of designs with unequal probabilities, which `svydesign()` creates with `pps = "overton"`, `ppsmat()`, `HR()` or `poisson_sampling()`. Before, as in version 1.0.1, they ignored these probabilities, without a message, and could be too small or too large. Designs with `pps = "brewer"` do not change.
* The functions of the `survey` package, such as `svymean()`, work in a domain of these designs after `convey_prep()`. Before, they stopped with "undefined columns selected", which did not happen in version 1.0.1.
* The design effect is missing, with a warning, if the weights add up to less than the size of the sample, as in `svymean()`. Before, it was negative. With `deff = "replace"` it does not change.
* `convey_prep()` and the measures stop with a clear error in designs with two or more phases. Before, the error was about an object that was not found.
* `contrastinf()` works if an estimate has the name of a function, such as `c`, and if the expression is in a list with any name. It stops if there is more than one expression. Before, it returned only the one named `contrast`.
* `svyby()` with `covmat = TRUE` and replicate weights stops if an estimate does not exist in all the replicates, as when a domain has nobody in some of them. Before, these replicates were left out for all the domains, with a warning, so the variances of `vcov()` were not the squares of the standard errors. Use `covmat = FALSE`, or leave the domain out with `subset()`.
* `svyby()` with `covmat = TRUE` says when a function that is not of the package returns influence functions without all the rows of the design. Before, the error was about the size of a matrix.
* `h_fun()` returns 0 if all the incomes are equal, also when the sums have rounding errors. Before, it could return `NaN`, with a warning.
* `icdf()` works in replicate-weighted designs, as its help page says. Before, it stopped with an error.
* `densfun()` and `icdf()` stop if `x` is not one number or if there are several variables, and `densfun()` if `h` is not positive. Before, they returned one wrong number, or a negative density.
* `svywattsdec()` in replicate-weighted designs gives the right inequality among the poor, `theil(poor)`, if each person has a threshold, as in `abs_thresh = ~ z`. Before, it was the index of the incomes, and not of the incomes divided by the thresholds, so the components did not add up. The error is also in version 1.0.1. With one threshold for everyone, the result is the same.
* `svygeidec()` and `svyjdivdec()` accept crossed groups again, such as `subgroup = ~ region:sex`, as in version 1.0.1, and so does `svyafcdec()`. Since version 1.1.0, they used only the first variable, without a message.
* The functions stop if a formula has more variables than the ones they use. Before, `svygini(y1 ~ y2 , design)` gave the index of `y1` with the name of `y2`, and `~ cbind(y1 , y2)`, `sex = ~ sex + region` or `abs_thresh = ~ a:b` used only the first one.
* The functions stop with a clear error if the incomes, or the ages of `svyrmir()`, are not numbers.
* The measures that divide by the threshold, or use its logarithm, stop if it is zero or negative: `svywatts()`, `svywattsdec()`, `svyfgt()` and `svyfgtdec()` with `g > 0`, `svyrmpg()`, and `svyrich()`, except for the proportion of rich people. Before, `svyfgt()` could give a poverty gap of -5, and `svywatts()` gave 0. If only the relative threshold of a replicate is zero or negative, the standard error is missing. The other measures give a warning if a relative threshold is zero or negative.
* The orders of the quantiles, `alpha` and `quantiles`, must be one number between 0 and 1, and `percent` must be one positive number. Before, `svyisq(~ y , design , alpha = 20)` gave the total of everyone, and two values gave wrong results or unclear errors. In the same way, `g` and `agelim` must be one number.
* `svyfgt()` with `g > 0` gives the standard error of linearized designs also if someone has an infinite income, who is not poor. `svylorenz()` returns `NA` in this case, and not a curve of zeros.
* `svyisq()`, `svyqsr()` and `icdf()` return `NA`, with a missing standard error, if nobody is in the domain. Before, in replicate-weighted designs, the first returned 0 and the second stopped, and `icdf()` had a standard error of 0 in linearized designs.
* `densfun()` and `icdf()` work in database-backed designs. Before, they stopped or, if the session had a variable with the name of the one of the design, they used it.
* `convey_prep()` and the measures stop if a replicate-weighted design has missing weights. `svrepdesign()` accepts them in a formula, but leaves these rows out of the weights only, so the other weights were given to the wrong people.

## Documentation

* The examples of the help pages run only if the `laeken` package, whose data they use, is installed. Before, without it, they stopped with an error in `R CMD check`.
* The pages of `svyarpt()`, `svyiqalpha()`, `svypoormed()` and `svyrmir()` say which arguments of `survey::oldsvyquantile()` they use, and how to give them. So do the ones of `svyarpr()`, `svyfgt()`, `svywatts()` and `svyrich()`, which named other functions. The references to Osier (2009) and to Lerman and Yitzhaki (1989) are corrected.
* The page of `svygini()` says when the difference between the two estimators matters, and that negative incomes are accepted.
* The page of `svyzenga()` and the vignette on its estimators say that the default, `estimator = "barabesi"`, is much too high in small samples or domains and with low inequality, and recommend `estimator = "langel"` there. With 100 people and an index of 0.59, the default was 5% too high in a simulation, and its 95% intervals had the index in 78% of the samples. The page also has the term of the linearized variable of `"langel"` for people with no income.
* The page of `svylorenz()` describes the object that the function returns. The page on linearized variables explains the attribute `index`, and gives the exact difference between the Gini coefficient and the mean of its recentered influence function.
* The pages of the measures that depend on a quantile or on a relative threshold have a section about incomes with many equal values, such as rounded incomes, with which the standard errors of linearized designs can be wrong.
* The page of `h_fun()` says that the bandwidth `"N"` depends on the scale of the weights, and that a bandwidth that is too wide can make the standard errors of measures with relative thresholds too small, not only too large.
* The page of `svyiqalpha()` says that a quantile at an exact share of the population can change with the scale of the weights, as in the `survey` package. The page of `svyrich()` gives the values of `g` of each measure. Small errors in the pages of `svyrmir()`, `svyrmpg()`, `svyisq()`, `densfun()` and `h_fun()` are corrected.
* The pages of `svygeidec()` and `svyjdivdec()` say that the inequality between groups is too high on average, and its standard error too large, if the means of the groups are close for the size of the sample. The page of `svyfgtdec()` calls the income gap ratio by its name.
* The page of `svyafc()` says when the standard error of the intensity is equal to equation 8.17 of Alkire and others (2015). The page on linearized variables says that the mean of the recentered influence function is close, but not equal, to an estimate that depends on a quantile.
* The page of `convey_prep()` says how strata with only one cluster are treated, that designs with two or more phases are not supported, and that `svydesign()` ignores the argument `pps` if the data are in a database. The page of `svyby()` says what happens if a domain has nobody in some replicates.
* The pages of the poverty and richness measures say what happens if the threshold is zero or negative. The ones of `svylorenz()`, `svyqsr()`, `svygpg()` and `svyrmir()` say when negative incomes leave the result without a clear meaning. The ones of `svygeidec()` and `svyjdivdec()` say what is missing if a group is not known.
* The numbers of the simulations on the help pages have their conditions: the ones about incomes with many equal values, which `svywatts()` and `svyafc()` now have too, about the bandwidth `"N"`, and about `svyfgtdec()`.
* The page of `svyrich()` says that the confidence intervals of `type_measure = "FGTT2"` can be much too narrow if the incomes have a heavy upper tail.
* The page of `svylorenz()` says which Gini coefficient is the one of the empirical curve. The page of `multidimensional()` says which options are experimental. The vignette on domains says that `svyafc()` and `svyafcdec()` need `convey_prep()`.
* The pages of the measures say what the object that they return has, and what happens in a domain with nobody or with incomes that are not positive. The titles and descriptions of `svyiqalpha()`, `svyisq()`, `svygpg()`, `svyarpt()`, `densfun()`, `icdf()` and `h_fun()` say what is estimated, and `icdf()` has its formulas.
* The comments of the examples of `svyrich()` have the right thresholds, and the examples of `svyqsr()` with missing incomes use an income that has them.
* The description of the package and the README say what the package does, and the citation has the title of the package.

## Tests

* `test-designs.R` compares all the measures in domains with the `survey` package, with a stratum of one cluster outside or inside the domain. `test-svyby.R` checks what happens if a domain has nobody in some replicates, and `test-contrastinf.R` is new.
* `test-arguments.R` checks the position of `return.replicates` in the two decompositions, and that `svyatk()`, `svygei()` and `svyjdiv()` do not accept incomes of zero.
* `test-linearized.R` checks, by hand, the variance of all the measures in replicate-weighted designs with `mse = TRUE`, and compares the design effects of domains with the ones of the `survey` package. `test-return.if.R` checks the influence functions with missing incomes. `test-derivatives.R` covers `svyatk()`, `svygei()` and `svygeidec()` with other values of `epsilon`.
* `test-derivatives.R` also compares with formulas by hand, in the two kinds of design, the measures with relative thresholds with other values of `quantiles`, `percent` and `g`, and with `strict = TRUE` and many people exactly at the threshold. `test-svyqsr.R` does the same for other groups. `test-icdf.R` compares `icdf()` in replicate-weighted designs with `svymean()`. The files of the corrections above check them.
* `test-svygei.R` compares `svygei()` with the formulas of Biewen and Jenkins (2003), `test-svyzenga.R` the default estimator with the one of Barabesi and others (2016), and `test-svylorenz.R` the linearized variable of the curve, and what is drawn in the graph, all written by hand. `test-derivatives.R` does the same for the components of `svyfgtdec()` and `svywattsdec()` with relative thresholds, `test-svygeidec.R` for the components of Shorrocks (1984), and `test-svyafc.R` for the measures and the contributions of `svyafc()` and `svyafcdec()` with relative thresholds, several dimensions, gaps, `count_fun` and missing values. `test-published.R` has the components of Aristondo and others (2010) with `g = 3`, and `test-linearized.R` and `test-svyafc.R` compare design effects with the `survey` package. `test-designs.R` checks negative calibrated weights, and `test-without-convey_prep.R` replicate weights in rows with a sampling weight of zero, in all the measures that do not need `convey_prep()`.

# convey 2.1.1

This version brings several variables to `svylorenz()`. No estimate or standard error changes in the calls that worked before.

## New

* `svylorenz()` accepts several variables, such as `~ y1 + y2`. The result has the curve of each one, with names such as `y1.L(0.5)`, and the covariances between them, so `svycontrast()` gives the standard error of the difference between two curves at a quantile. The curves are drawn in the same graph, with a legend, and `curve.col` can have one color for each. The results with one variable do not change.

## Corrections

* `svylorenz()` returns `NA` if all the incomes are missing, and in `svyby()` with `covmat = TRUE` for the domains with a missing income in linearized designs. It also works if some replicates have nobody from the domain, which are left out, with a warning. Before, the three cases stopped with an error.
* The confidence intervals in the graph of `svylorenz()` have the level `1 - alpha`: with the default, `alpha = .05`, they are now the estimate plus or minus 1.96 standard errors, a 95% interval. Before, they used 1.645 standard errors, a 90% interval. The estimates and the standard errors do not change.

## Documentation

* The descriptions of `svywatts()`, `svyjdivdec()` and `svypoormed()`, which were the ones of other measures, and the one of `svyqsr()`, which was cut at a percent sign, are corrected. The page of `svyafc()` explains the difference between the variance of the index and equation 8.11 of Alkire and others (2015).

## Tests

* `test-svylorenz.R` compares the curves of two variables with the ones of separate calls, and the standard error of their difference with a calculation by hand. `test-arguments.R` and `test-several-variables.R` do not expect an error from `svylorenz()` with two variables anymore.

# convey 2.1.0

This version completes the multidimensional measures of version 2.0.0 and corrects `svyrmir()`. No other estimate or standard error changes.

## New

* The argument `estimator` of `svygini()`, from version 1.2.2, also works with several variables and with `return.if`.
* `svyafcdec()` has `type = "poor"`, the share of the poor that is deprived in each dimension. With `type = "censored"`, the result also shows the raw rates, the share of the whole population deprived in each dimension, in the table and in the graph.

## Corrections

* `svyrmir()` with a missing age and `na.rm = FALSE` returns `NA` in linearized designs, as it already did in replicate-weighted designs. Before, the people with a missing age were left out without a warning. The results with `na.rm = TRUE` do not change.
* `svyrmir()` in replicate-weighted designs stops with an error if nobody in the domain is above or below `agelim`, as it already did in linearized designs. Before, it returned `NA` without a message.
* In designs without `convey_prep()` whose rows have text as names, the attribute `index` of the linearized variables has the positions of the rows. Before, it was missing, with a warning.
* The methods for objects of class `cvydstat`, which no function returns, were taken out. The help pages of the decompositions now give the class of their results, `cvystat`.

## Printed results and documentation

* `summary()` of a `multidimensional()` object shows all the values of `k` that make a difference if there are up to 60, and the combinations of deprivations if there are up to 20. Before, with more than 20, the table had only 12 equally spaced values, without saying so, and the graph drew steps between them, as if nothing changed there. With more than 60, the table still has 12 values and the `k` of the object, a line says that they are only some, and the graph joins them with lines.
* The tables of `multidimensional()` and of its `summary()` show the shares of the weights with one decimal. With whole numbers, two dimensions with 12.5% each appeared as 12% and 12% in a block of 25%.
* A share that is not zero but would be printed as 0% is printed as "<0.1%", or as "<1%" where the shares have no decimals. In the same way, ">99.9%" or ">99%" is printed in place of 100%.
* `summary()` with `type = "missing"` does not print the numbers of missing dimensions that nobody has.
* The errors about a threshold that does not fit its variable say what the variable is and what the threshold must be.
* The vignette on multidimensional poverty defines the three measures before showing them, and its design has the household as the sampling unit.

## Tests

* `test-svygini.R` compares `estimator = "eurostat"` with `laeken::gini()` and with the formulas of Langel and Tillé (2013). `test-published.R` has the values published with `laeken`.
* The tests that run on all the measures now include all the estimators: `estimator = "eurostat"` of `svygini()` and `estimator = "langel"` of `svyzenga()`, which was in only some of them. In `test-derivatives.R`, the second uses a larger change of the weights, because its estimate has a larger rounding error.
* The helper `is_relative()` of the tests is now `is_relative_measure()`, because the package has a function with the first name, and the helpers attach `survey` where the functions loaded by devtools find it. Before, `devtools::test()` failed in many files if `survey` was not attached.
* `test-properties.R` checks properties that the measures must have, whatever the way they are computed: the unit of the incomes, repeated populations, transfers from the rich to the poor, and the focus and monotonicity of poverty measures, including the ones of `svyafc()`.
* `test-designs.R` checks calibrated weights, strata with only one cluster, and variables created by `update()` in databases.
* `test-multidimensional.R` and `test-summary-multidimensional.R` have the new texts of the errors, the shares with one decimal and the values of `k` of measures with more than 20 of them. New tests cover small shares, 8 dimensions in 4 blocks, and tables that have only some of the values of `k`.

# convey 2.0.0

This version brings the multidimensional poverty measures. The results of the other functions do not change, except for the covariances described below.

## New

* `multidimensional()` creates an object with the dimensions of a multidimensional measure: the threshold of each one, the weights and, optionally, blocks of dimensions and the poverty cutoff `k`. The dimensions can be numeric, with an absolute or a relative threshold, ordered, logical or 0/1, or have categories without an order. The object has methods for `print()`, `plot()`, `update()`, `[`, `weights()`, `formula()` and `as.data.frame()`.
* `summary()` of this object checks it with the data, before a measure is estimated: who is poor with each value of `k`, the deprivation in each dimension, the missing values, and the overlap between dimensions. `plot = TRUE` draws the result.
* `svyafc()` is back, with the measures of Alkire and Foster (2011). It was taken out in April 2021. It returns the poverty rate, the intensity and the index with their covariances, for linearized, replicate-weighted and database-backed designs, and works in `svyby()` with `covmat = TRUE`. These are the differences from the old function:
    * the thresholds and the weights come from `multidimensional()`. The arguments `cutoffs` and `dimw` give an error;
    * the weights do not have to add up to 1, and `k` is in the unit of the weights;
    * the counts are compared with `k` with a tolerance. Before, a person whose count was equal to `k` could be counted as not poor because of rounding;
    * thresholds can be relative, and their variance is part of the standard errors;
    * `count_fun` applies a function to the count of deprivations, for measures such as the ones of Chakravarty and D'Ambrosio (2006).
* `svyafcdec()` is also back, with the decompositions of the index of `svyafc()`: the contribution of each dimension, block of dimensions or subgroup, and the share of people deprived in each dimension, for everyone or only for the poor. Each call gives one of them, chosen with `type`, with its covariances, instead of a list with all of them. It accepts the same designs and thresholds as `svyafc()`.
* `plot()` of the results of `svyafc()` and `svyafcdec()` draws the estimates with 95% confidence intervals.
* The vignette "Multidimensional poverty: from the dimensions to the decompositions" follows one example through these functions.

## Covariances between domains

* In `svyby()` with `covmat = TRUE`, an estimate that does not exist in a domain has missing covariances, and the ones of the other estimates are computed. This happens with the intensity of `svyafc()` where nobody is poor.

## Tests

* New files for `multidimensional()`, its `summary()`, `svyafc()` and `svyafcdec()`. They include the examples of Alkire and others (2015, box 5.5 and tables 5.3, 5.4, 5.6 and 7.2), and the results of the functions of the branch `svyafc`, stored in `reference-svyafc.rds` and `reference-svyafcdec.rds`, to `1e-10`. `test-quick.R`, which also runs on CRAN, has one more test, of `svyafc()`.

# convey 1.3.1

This version only changes the tests. The functions are the ones of version 1.3.0, and so are the results.

## Tests

* The 57 test files that came from version 1.2.0 and before, many of them copies of each other with another function or threshold, are now one file for each function, with the same checks for all of them. The checks are in `helper-measures.R`, and the data and the designs in `helper-designs.R`. The bootstrap replicates have a fixed seed, so the tests give the same result in every run.
* The new tests run all the code of the package that the old ones ran. Where two files had different tolerances for the same call, the smaller one is used. `svyby()` is checked with both `covmat = FALSE` and `covmat = TRUE`.
* The standard errors of `svypoormed()` and `svyrmpg()` in the full sample are now compared with the ones of the `vardpoor` package. These comparisons were skipped.
* New tests:
    * `test-quick.R` runs in about one second, also on CRAN, where all the tests were skipped. It runs every function on a two-stage sample of the `survey` package and compares the results with stored values;
    * `test-published.R` compares the results with published values (Haughton and Khandker, 2009; Aristondo and others, 2010; Alfons and Templ, 2013) and with formulas of papers written by hand (Blackburn, 1989; Zheng, 2001; Osier, 2009; Rohde, 2016);
    * the results of version 1.0.1, stored in `reference-1.0.1.rds`, to `1e-10`. The results changed on purpose since then are listed in `helper-reference.R` with their reason, and their new values are in `reference-changes.rds`. `svyrich()` is compared with `bandwidth = "N"`, the only rule of that version;
    * linearized variables against numerical derivatives of the estimates or, if they use a density, against the formulas written by hand;
    * covariances between domains, every measure in domains selected with `[`, kinds of replicate weights, missing incomes, thresholds that vary by person, incomes exactly at the threshold, design effects, replicates, printed output and error messages.

# convey 1.3.0

The defaults of the new arguments keep the previous results, except for the bandwidth of `svyrich()` and where the section "Corrected results" says otherwise.

## New

* `convey_prep()` is required only by the measures with a threshold estimated from the full sample: `svyarpt()`, `svyarpr()`, `svypoormed()`, `svyrmpg()`, and the poverty and richness measures with `type_thresh = "relq"` or `"relm"`. All other measures, including the ones with an absolute threshold, work on any design. The error message says why the function is needed.
* `formula` accepts several variables, such as `~ y1 + y2`. The result has the covariances between the estimates, so `svycontrast()` gives the standard error of a difference, such as the one between two Gini coefficients. The decompositions and `svylorenz()` still accept only one variable, and say so in the error.
* `return.if`, in all measures, chooses the scale of the linearized variables that are returned: `"linearized"`, `"influence"`, `"hampel"` (the influence function) or `"rif"` (the recentered influence function, for regressions). The arguments `linearized` and `influence` still work, with the same meaning.
* `strict = TRUE`, in the poverty measures, counts as poor only the people with incomes below the threshold. The default still includes the people with incomes equal to it.
* `bandwidth`, in the measures that estimate a density, accepts the rules `"N"`, which uses the population size and is the default of all functions except `svyrich()`, `"n"`, which uses the sample size, and `"robust"`, which also uses the interquartile range, or a number. With a heavy upper tail, the first two can give standard errors that are much too large in linearized designs. `h_fun()` has the argument `rule` for the same choice.
* `svyby()` with `thresh = TRUE` returns the threshold in the attribute `thresh`.
* Printing a domain of a design prepared with `convey_prep()` shows how many rows it has, such as in "Domain: 1317 of 14827 rows". `nrow()` counts the full sample, because a domain keeps all the rows. To count the rows of a domain, use `unwtd.count()` of the `survey` package.
* `svyzenga()` has the argument `estimator`. The default, `"barabesi"`, is the estimator of the previous versions, by Barabesi, Diana and Perri (2016). `"langel"` is the one of Langel and Tillé (2012), which does not depend on the order of people with the same income, and is zero if all incomes are equal.
* In replicate-weighted designs, all measures return the linearized variables with `linearized = TRUE` or `return.if`. Some ignored the argument.

## Corrected results

* Standard errors of `svyrich()` in linearized designs, with `type_thresh = "relq"`, and with `type_thresh = "relm"` for the headcount (`type_measure = "FGTT1"`, `g = 0`). The default bandwidth is now `"robust"`, and it was `"N"`, which gives standard errors that are too large when the incomes have a very heavy upper tail. With the new default, the function reproduces the rejection rates of Brzezinski (2014, Table 2) in samples of 1,000 and 5,000 people, for the three distributions of the paper. The estimates do not change. `bandwidth = "N"` gives the previous standard errors.
* The last component of `svyfgtdec()`, the inequality of the poverty gaps, in replicate-weighted designs with incomes equal to the threshold. It left these people out, while the other components counted them as poor. The estimate and its standard error were smaller than the right ones, and the components did not add up. Linearized designs were right.
* The linearized variables of `svyrmir()` and `svyrmpg()` in replicate-weighted designs have one row for each row of the design.

## Documentation

* The help pages of the decompositions (`svyfgtdec()`, `svywattsdec()`, `svygeidec()`, `svyjdivdec()`), and of `svywatts()`, `svyjdiv()` and `svyisq()`, say how the estimates and the standard errors were verified, and which ones have no published value to compare with.
* The options that were not matched with a published result are experimental: the argument `strict`, and the options of `bandwidth` other than `"N"` (except `"robust"` in `svyrich()`, which reproduces Table 2 of Brzezinski, 2014). Each call that uses one of them gives a warning of class `convey_experimental`; `suppressWarnings(..., classes = "convey_experimental")` hides it.
* Three vignettes: one on domains, one on large surveys, and one that compares the two estimators of the Zenga index by simulation.
* The help page of each measure has the formulas of the estimator and of its linearized variable, and says how people with incomes equal to the threshold are treated. The one of `svygini()` says how tied incomes enter the linearized variable. The new help page `linearized_variables` has what the measures have in common.

## Tests

* New test files for the new arguments. In `test-extract_svyrich.R`, the comparison of the standard errors of domains with the bootstrap uses `bandwidth = "N"`, the previous default. A new one, with the same limit, uses the new default and leaves out the household size with only two households.

# convey 1.2.2

* `svygini()` has the argument `estimator`. The default, `"osier"`, is the estimator of Osier (2009) that it always used, whose result changes if all the weights are multiplied by a constant. `"eurostat"` is the one of Eurostat and of `laeken::gini()`, which does not depend on the scale of the weights. The help page has both formulas, and explains when the difference matters (#484).

# convey 1.2.1

* `[` never drops rows from a design prepared with `convey_prep()`. As `subset()`, it sets to zero the weights of the rows outside the domain, now also in replicate-weighted designs. Version 1.2.0 dropped the rows of these designs, so functions with a relative poverty or richness threshold stopped with an error. This also happened with `subset()` on multiply imputed designs, such as the ones of the Survey of Consumer Finances, because the `subset()` of the `survey` package uses `[` on each imputation.
* The estimators of the `survey` package, such as `svymean()`, `svyvar()` and `svyglm()`, give on a domain the same results as without `convey_prep()`. In version 1.2.0, the domains made with `subset()` changed the AIC of `svyglm()` and, in replicate-weighted designs, the design effects and the results of `svyvar()`, because these functions count the rows with a weight of zero. The new help page `?convey_and_survey` explains how the two packages work together.
* `[` has a new use for the argument `drop`. With `drop = TRUE`, it returns the domain as a design of the `survey` package, without `convey_prep()`, such as in `design[, , drop = TRUE]`. The default is now `FALSE`; before, the argument was not used.
* `[` stops with an error if a row is selected more than once, because a domain cannot repeat rows.
* `filter()` of the `srvyr` package works on designs prepared with `convey_prep()`, and gives the same results as `subset()`. In version 1.2.0, the functions of convey stopped with an error after it. In `summarise()`, `n()` and `unweighted(n())` count the rows of the domain; in version 1.2.0, `unweighted(n())` counted the full sample in every group of linearized designs, without a warning.
* The measures with a relative poverty or richness threshold stop with an error when they are called inside `summarise()` of the `srvyr` package on a domain or group, because it only gives the incomes of the group. Version 1.2.0 returned a wrong result, without a warning, in linearized designs. Use `svyby()`.

# convey 1.2.0

## New

* `abs_thresh` accepts a variable of the design, such as `abs_thresh = ~ z`, in `svyfgt()`, `svyfgtdec()`, `svywatts()`, `svywattsdec()` and `svyrich()`. Each person has the poverty or richness threshold of the row, also in domains and in database-backed designs. A numeric vector is still accepted, and must have one value for each row of the design. With `na.rm = TRUE`, rows with a missing threshold are dropped.

## Corrected results

* `svygpg()` finds men and women by the labels of `sex`, and stops with an error if they are not 'male' and 'female'. Before, it took the first level as women, so it returned a wrong gap, without a warning, when "male" was the first level, as in the `eusilc` data of the `laeken` package.
* Standard errors of `svyfgt()`, `svyfgtdec()` and `svywattsdec()` in linearized designs, with a relative threshold and incomes exactly at the threshold, which happens with rounded incomes. The ones of the poverty rate, and of the measures that use it, were missing, and so were the design effects of the poverty rate in replicate-weighted designs.
* Standard errors of `svyarpt()` in replicate-weighted designs when `percent` is not 0.6, because the replicates always used 0.6.
* Standard errors of `svyfgtdec()` in replicate-weighted designs with a relative threshold, which left out the variability of the threshold. They are now the ones of `svyfgt()`.
* Standard errors of `svyrich()` with `type_measure = "FGTT1"`, `g = 0` and a relative threshold in linearized designs, which left out the variability of the threshold. They are now the ones of `svyfgt()` with `g = 0` at the same threshold.
* Linearized variables and design effects of `svyfgt()` and `svyrich()` in replicate-weighted designs with `type_thresh = "relq"`, which used the density of the incomes at the threshold and not at the quantile. The standard errors do not change. The ones of `svyrich()` with `type_measure = "FGTT1"` and `g = 0` also change with `type_thresh = "relm"`.

Except for `svygpg()`, no estimate changes. No other standard error changes. In replicate-weighted designs, the design effect of `svylorenz()` at the quantile 1, where the curve is always 1, is `NaN`, as it is at the quantile 0. It was the ratio of a rounding error to zero.

## Speed

* With replicate weights, the incomes are sorted once, and not in each replicate, in `svygini()`, `svyzenga()`, `svylorenz()`, `svypoormed()` and `svyrmpg()`.
* With replicate weights, the logarithms and powers of the incomes are computed once, and not in each replicate, in `svygei()`, `svygeidec()`, `svyatk()`, `svyjdiv()` and `svyjdivdec()`.
* The poverty and richness measures compute the gap only for the people below or above the threshold, in `svyfgt()`, `svyfgtdec()`, `svywatts()`, `svywattsdec()` and `svyrich()`.

# convey 1.1.0

## Designs and domains

* `convey_prep()` no longer stores a copy of the design inside the design. It stores the weights of the full sample in `full_weights`, and a domain is now defined by its weights: `subset()` keeps every row, and sets to zero the weights of the rows outside the domain. The objects are smaller, and the estimates in domains and with replicate weights are faster.
* `convey_prep()` must be run right after the design is created or, if the weights are calibrated with `postStratify()`, `calibrate()` or `rake()`, right after the calibration. The functions now stop with an error if the weights were changed after `convey_prep()`. Before, the poverty thresholds came from the weights before the calibration, without a warning.
* Replicate-weighted designs with the weights given as a data frame, such as `svrepdesign( weights = data[ "w" ] , ... )`, need `convey_prep()` before any function, and the functions stop with an error without it. Before, the standard errors were missing, and the poverty measures failed even after `convey_prep()`.
* `convey_prep()` converts designs with `combined.weights = TRUE` to `combined.weights = FALSE`. The results are the same.
* In replicate-weighted designs, `[` drops the rows, as in the `survey` package. Functions that need the full sample, such as those with a relative poverty threshold, stop with an error on such a domain: use `subset()` or `svyby()`.
* `update()` on a domain no longer changes a relative poverty threshold, and the design no longer grows on each call. The `update` method of the package was removed, because the one of the `survey` package now works.
* The attribute `full_design` is now a small list with the replicate weights of the design and their scales, and not a copy of the design.

## Covariances between domains

* `svyby()` with `covmat = TRUE` works for all functions, in linearized and in replicate-weighted designs, also with relative poverty thresholds. The covariances can be used with `svycontrast()`.
* All functions return the influence functions of linearized designs with `influence = TRUE`, the linearized variables with `linearized = TRUE`, and, for replicate-weighted designs, the replicates with `return.replicates = TRUE`. The exception is `linearized` for `svyarpt`, `svyarpr`, `svypoormed`, `svyrmpg`, `svyrmir`, `svygpg` and `svyiqalpha`, which is only for linearized designs. The linearized variables have one value for each row of the design.
* In linearized designs, `linearized`, `influence` and `index` now cover all the rows of the full sample, with zeros outside the domain, and not only the rows of the domain. Code that fills one vector with the influence functions of several domains by their `index` must add them, because each one now has all the rows. Better, use `svyby()` with `covmat = TRUE`, which gives the covariances directly.

## Corrected results

* Standard errors with `na.rm = TRUE`, when there are missing incomes, of `svypoormed`, `svyrmpg`, and of `svyfgt`, `svyfgtdec`, `svywatts`, `svywattsdec` and `svyrich` with `type_thresh = "relq"`, in linearized designs.
* Standard errors of `svyrmir` in calibrated and post-stratified designs, which were too small.
* Standard errors of `svyrich`, `svyfgt`, `svyfgtdec`, `svywatts` and `svywattsdec` with an absolute threshold, in a domain without missing incomes of a linearized design that has them, such as `subset( design , !is.na( income ) )` without `na.rm = TRUE`. They were missing or, without a warning, wrong.
* `svywattsdec` returns the poverty threshold with `thresh = TRUE`. Before, it ignored the argument.
* Standard errors with `abs_thresh` given as one value for each row of the design. In replicate-weighted designs they were wrong, also in the full sample, and in linearized designs they were wrong in domains. The estimates of the full sample do not change.
* The covariance terms of the design effect of `svylorenz`. The design effects do not change.

## Names

* With replicate-weighted designs, the columns of `svyby()` have the same names for all functions: the name of the variable follows `se` (`svyrich` and `svywatts` changed) and `DEff` (`svyfgt`, `svyrich` and `svywatts` changed). The design effects of `svylorenz` have the names of the quantiles, also in linearized designs.
* The replicate version of `svyfgtdec` has the class `cvystat`, as the other functions do.
