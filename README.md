# shiny-hydrographs

A Shiny app for making water level and LNAPL hydrographs from ESdat and EQuIS
gauging exports. It reads the upload with `gRs::data_processor()`, plots each
location with ggplot2, and exports PNG, multi-page PDF and Excel.

## Run it

The app uses [gRs](https://github.com/jenright-git/gRs), which is on GitHub
rather than CRAN:

```r
install.packages(c("shiny", "bslib", "ggplot2", "patchwork", "dplyr",
                   "colourpicker", "bsicons", "DT", "tibble", "openair",
                   "writexl", "ragg"))
remotes::install_github("jenright-git/gRs")

shiny::runApp()
```

Upload an ESdat gauging report or an EQuIS Water Levels II export (.xlsx or
.xls).

## Tests

`tests/testthat/test-smoke.R` starts the app with `shiny::testServer()` and
loads a small made-up gauging sheet. Run it with:

```r
testthat::test_dir("tests/testthat")
```

GitHub Actions runs these tests on every push and pull request, and weekly
against the latest gRs. gRs's own downstream workflow also runs them against
each new gRs, so a gRs change that would break the app shows up before the
app is redeployed.

## Deployment

Deployed on Posit Connect Cloud. `manifest.json` records the package versions
the deployment installs, including the gRs commit, so redeploy after a gRs
release to pick it up.
