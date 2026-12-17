# Build a package website ----

## Libraries ----
library(pkgdown)
library(callr)

## Utils ----
source(file.path(".", "tools", "data-prepare-utils.R"))
source(file.path(".", "R", "checks-assert.R"))

## Input args ----
arg_list <- commandArgs(trailingOnly = TRUE)
check_arg(x = arg_list, size = 5)

PKG_DIR <- arg_list[1]
check_non_missing_value(PKG_DIR)

BUILD_SITE <- as.logical(arg_list[2])
check_non_missing_value(BUILD_SITE)

PUBLISH_SITE <- as.logical(arg_list[3])
check_non_missing_value(PUBLISH_SITE)

INCLUDE_KEYWORDS <- as.logical(arg_list[4])
check_non_missing_value(INCLUDE_KEYWORDS)

SPLIT_REFERENCE_INDEX <- as.logical(arg_list[5])
check_non_missing_value(SPLIT_REFERENCE_INDEX)

## Build site ----
# run once:
if (BUILD_SITE) {
  # To clean any existing site on local machine
  pkgdown::clean_site(pkg = PKG_DIR)

  # Caution of overwriting any existing `_pkgdown.yml` file
  # usethis::use_pkgdown()

  # To check pkgdown configuration: `_pkgdown.yml`
  pkgdown::check_pkgdown(pkg = PKG_DIR)

  ### To add searchable keywords ----
  if (INCLUDE_KEYWORDS) {
  # Add a list of searchable keywords and 
  # filter/search box in the Reference page of pkgdown
  callr::rscript(
    script = file.path(PKG_DIR, "pkgdown", "search-box.R"),
    wd = PKG_DIR,
    cmdargs = list(PKG_DIR = PKG_DIR)
  )
}
  # To build a site
  pkgdown::build_site(devel = TRUE, preview = FALSE)

  ## To split reference index page ----
  if (SPLIT_REFERENCE_INDEX) {
    callr::rscript(
      script = file.path(PKG_DIR, "pkgdown", "split-index.R"),
      wd = PKG_DIR,
      cmdargs = list(PKG_DIR = PKG_DIR)
    )
  }
  
  # Preview local version
  # pkgdown::preview_site(pkg = PKG_DIR, preview = TRUE)
}

# Publish website online ----
if (BUILD_SITE == FALSE) PUBLISH_SITE <- FALSE
# To publish a site online via GitHub repo: set `PUBLISH_SITE <- TRUE`
if (PUBLISH_SITE) {
  pkgdown::deploy_to_branch(pkg = PKG_DIR)
}
