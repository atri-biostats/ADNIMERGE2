# Package Build ----
## Libraries ----
library(devtools)
library(tidyverse)
library(callr)
library(this.path)

## Set working directory ----
## To set project directory as a working directory
cur_script_dir <- this.path::here()
proj_dirname <- dirname(cur_script_dir)
setwd(proj_dirname)

## Data preparation ----
DATA_DOWNLOADED_DATE <- "2026-10-01" # Data downloaded date YYYY-MM-DD format
UPDATE_DATADIC <- TRUE # Please see `Update DATADIC` section in the `./data-raw/data-prep.R`
callr::rscript(
  script = "./data-raw/data-prep.R",
  wd = ".",
  cmdargs = list(
    DATA_DOWNLOADED_DATE = DATA_DOWNLOADED_DATE,
    UPDATE_DATADIC = UPDATE_DATADIC
  )
)

### Replace coded values with actual values ----
DECODE_VALUE <- TRUE
USE_UPDATED_DATADIC <- UPDATE_DATADIC
if (DECODE_VALUE) {
  callr::rscript(
    script = "./data-raw/data-prep-recode.R",
    wd = ".",
    cmdargs = list(USE_UPDATED_DATADIC = USE_UPDATED_DATADIC)
  )
}

### Create data category for pkgdown -----
# Recommended to run this line to categorize data files for pkgdown website
CREATE_DATA_CATEGORY <- TRUE
if (CREATE_DATA_CATEGORY) {
  callr::rscript(
    script = "./data-raw/data-prep-category-pkgdown.R",
    wd = "."
  )
}

## Generate PACC score input data ----
VIGNETTE_DIR <- file.path(".", "vignettes")
TOOLS_DIR <- file.path(".", "tools")
TEST_DIR <- file.path(".", "tests", "testthat")

INCLUDE_PACC_DERIVED_DATA <- TRUE
if (!INCLUDE_PACC_DERIVED_DATA) {
  # Move PACC score related articles from "./vignettes" to "./tools" if PACC score is not included in package build
  callr::rscript(
    script = "./tools/remove-files.R",
    wd = ".",
    cmdargs = list(
      INPUT_DIR = VIGNETTE_DIR,
      OUTPUT_DIR = TOOLS_DIR,
      PATTERN = "ADNIMERGE2-PACC\\.Rmd$"
    )
  )
  # Transfer PACC unit test file
  callr::rscript(
    script = "./tools/remove-files.R",
    wd = ".",
    cmdargs = list(
      INPUT_DIR = TEST_DIR,
      OUTPUT_DIR = TOOLS_DIR,
      PATTERN = "test-baseline-pacc\\.R$|pacc-"
    )
  )
}

## Generate derived/analysis dataset ----
INCLUDE_DERIVED_DATASET <- TRUE

## Modify default PACC score related params YAML in vignettes
# Required to modify the default `INCLUDE_PACC` param YAML if:
#  I. PACC score input raw data are not generated or
#  II. To generate some derived dataset other than PACC score
MODIFY_PACC_PARAM <- FALSE
MODIFY_PACC_PARAM <- (INCLUDE_DERIVED_DATASET & !INCLUDE_PACC_DERIVED_DATA)
if (MODIFY_PACC_PARAM) {
  callr::rscript(
    script = "./tools/vignettes-yaml.R",
    wd = ".",
    cmdargs = list(
      INPUT_DIR = VIGNETTE_DIR,
      CURRENT_PACC_PARAM = "INCLUDE_PACC: TRUE",
      NEW_PACC_PARAM = "INCLUDE_PACC: FALSE"
    )
  )
} else {
  cli::cli_alert_info(
    text = "Not required to modify PACC score param YAML value in vignettes!"
  )
}

if (INCLUDE_DERIVED_DATASET) {
  # List of derived dataset
  DERIVED_DATASET_LIST <- c(
    "DM", "AE", "QS", "SC", "RS", "NV", "LB", "VS", "GF",
    "ADSL", "ADAE", "ADQS", "ADRS", "METACORES"
  )
  if (INCLUDE_PACC_DERIVED_DATA) {
    DERIVED_DATASET_LIST <- c("PACC", DERIVED_DATASET_LIST)
  }
  callr::rscript(
    script = "./tools/generate-derived-data.R",
    wd = ".",
    cmdargs = list(DERIVED_DATASET_LIST = DERIVED_DATASET_LIST)
  )
} else {
  DERIVED_DATASET_LIST <- NULL
  callr::rscript(
    script = "./tools/remove-files.R",
    wd = ".",
    cmdargs = list(
      INPUT_DIR = VIGNETTE_DIR,
      OUTPUT_DIR = TOOLS_DIR,
      PATTERN = "\\.Rmd$"
    )
  )
  # Transfer corresponding unit tests to "./tools"
  callr::rscript(
    script = "./tools/remove-files.R",
    wd = ".",
    cmdargs = list(
      INPUT_DIR = TEST_DIR,
      OUTPUT_DIR = TOOLS_DIR,
      PATTERN = "^test-derived|enrollment|blscreen"
    )
  )
}

## Generate documentations ----
callr::rscript(
  script = "./tools/document.R",
  wd = ".",
  cmdargs = list(
    DERIVED_DATASET_LIST = DERIVED_DATASET_LIST,
    USE_UPDATED_DATADIC = USE_UPDATED_DATADIC
  )
)

## Additional package related files ----
# run once:
# Package license
# usethis::use_mit_license()

# Package news
# Caution of overwriting any existing `NEWS.md` file
# # usethis::use_news_md()

PKG_ROOT <- "./"
BUILD_PACKAGE <- TRUE
if (BUILD_PACKAGE) {
  ## Finalize package building ----
  devtools::load_all(path = PKG_ROOT)
  devtools::document(pkg = PKG_ROOT)
  devtools::check(pkg = PKG_ROOT, error_on = "error", vignettes = INCLUDE_DERIVED_DATASET)
  pkg_dir <- devtools::build(pkg = PKG_ROOT, vignettes = INCLUDE_DERIVED_DATASET)
  install.packages(pkgs = pkg_dir, repos = NULL, type = "source")
  # Build README.md ----
  # devtools::build_readme()
}

# Build and publish site ----
# Suggest to set `PUBLISH_SITE <- FALSE` unless for production release
BUILD_SITE <- FALSE
PUBLISH_SITE <- FALSE
if (BUILD_SITE) {
  if (!BUILD_PACKAGE) {
    devtools::load_all(path = PKG_ROOT)
    devtools::document(pkg = PKG_ROOT)
  }
  callr::rscript(
    script = "./pkgdown/build-site.R",
    wd = ".",
    cmdargs = list(
      PKG_DIR = PKG_ROOT,
      BUILD_SITE = BUILD_SITE,
      PUBLISH_SITE = PUBLISH_SITE,
      INCLUDE_KEYWORDS = TRUE,
      SPLIT_REFERENCE_INDEX = TRUE
    )
  )
}
