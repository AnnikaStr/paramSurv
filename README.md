# paramSurv
`paramSurv` facilitates flexible and user-friendly parametric survival modelling with right-censored data, building on `gamlss2`.

## Installation

Since paramSurv builds on gamlss2, the development version of gamlss2 should be installed first:
```r
install.packages("gamlss2",  repos = c("https://gamlss-dev.R-universe.dev","https://cloud.r-project.org"))
```

The development version can be installed from GitHub:

```r
install.packages(c("usethis", "gitcreds", "remotes"))

usethis::create_github_token()
gitcreds::gitcreds_set()

remotes::install_github("AnnikaStr/paramSurv")
```

