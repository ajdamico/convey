# data and designs of the tests of the multidimensional measures

# the small sample, with one variable of each type and missing values in two of them
afc_data <- function()
  once("afc data" , {
    x <- small_data()
    n <- nrow(x)
    with_seed(11 , {
      x$z <- 9000 + 4000 * runif(n)
      x$wealth <- x$y * exp(rnorm(n , 0 , 0.5))
      x$school <- ordered(sample(c("none" , "primary" , "secondary") , n , TRUE) , c("none" , "primary" , "secondary"))
      x$nowater <- runif(n) < 0.2
      x$binary <- as.numeric(!x$nowater)
      x$water <- factor(sample(c("well" , "river" , "pipe") , n , TRUE , c(0.1 , 0.1 , 0.8)))
      x$school.na <- replace(x$school , sample(n , 80) , NA)
      x$water.na <- replace(x$water , sample(n , 60) , NA)
    })
    x
  })

afc_designs <- function()
  once("afc designs" , {
    d <- small_design(afc_data())
    list(
      linearized = convey_prep(d) ,
      poststratified = convey_prep(small_poststratified(d)) ,
      replicates = convey_prep(small_replicates(d))
    )
  })

afc_dimensions <- function(...)
  multidimensional(
    list(y = 10000 , school = "primary" , nowater = TRUE , water = list(deprived = c("well" , "river"))) , ...
  )
relq <- function(...) list(type_thresh = "relq" , ...)

quietly <- function(expr) suppressMessages(suppressWarnings(expr , classes = "convey_experimental"))

# estimates and covariances, without names
numbers <- function(x) unname(c(coef(x) , as.vector(vcov(x))))

# calls compared with the function of the branch svyafc, whose results are in
# reference-svyafc.rds. its weights add up to 1, and so does the scale of its k.
branch_cases <- function() {
  cases <- expand.grid(design = c("linearized" , "replicates") , domain = c("all" , "old") , k = c(0.3 , 0.5 , 1) , g = 0:2 , stringsAsFactors = FALSE)
  numeric <- cbind(cases , variables = "numeric")
  mixed <- cbind(cases[cases$g == 0 ,] , variables = "mixed")
  rbind(numeric , mixed)
}
branch_thresholds <- list(
  numeric = list(y = 10000 , wealth = 9000) ,
  mixed = list(y = 10000 , wealth = 9000 , school.na = "secondary")
)
branch_weights <- list(numeric = c(0.5 , 0.5) , mixed = c(0.5 , 0.25 , 0.25))
branch_design <- function(case) {
  d <- afc_designs()[[case$design]]
  if (case$domain == "old") subset(d , ag == "old") else d
}
