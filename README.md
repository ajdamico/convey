
<!-- badges: start -->
[![R-CMD-check](https://github.com/ajdamico/convey/workflows/R-CMD-check/badge.svg)](https://github.com/ajdamico/convey/actions)
<!-- badges: end -->

[![CRAN_Status_Badge](https://www.r-pkg.org/badges/version/convey)](https://cran.r-project.org/package=convey) 

[![CRAN monthly downloads](https://cranlogs.r-pkg.org/badges/convey)](https://cran.r-project.org/package=convey)

# convey

`convey` estimates measures of inequality, poverty, richness and multidimensional poverty from surveys with complex designs, with their standard errors. It works on the designs of the `survey` package, with strata and clusters or with replicate weights. It also has decompositions of these measures, and covariances between domains.

Install the version on CRAN with:

``` r
install.packages("convey")
```

After creating the design, run `convey_prep()` on it, and then the measures:

``` r
library(survey)
library(convey)
data(eusilc, package = "laeken")

design <- svydesign(ids = ~db030, strata = ~db040, weights = ~rb050, data = eusilc)
design <- convey_prep(design)

svygini(~eqIncome, design)
svyby(~eqIncome, ~rb090, design, svyarpr)
```

The formulas and more examples are in the book: https://www.convey-r.org/
