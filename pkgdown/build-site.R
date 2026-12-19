# Build and optionally publish the completed website, including split indexes.
# Usage from the package root:
# Rscript pkgdown/build-site.R . TRUE FALSE TRUE TRUE
arg_list <- commandArgs(trailingOnly = TRUE)
if (length(arg_list) != 5L) {
  stop("Expected PKG_DIR, BUILD_SITE, PUBLISH_SITE, INCLUDE_KEYWORDS, SPLIT_REFERENCE_INDEX")
}
PKG_DIR <- normalizePath(arg_list[[1L]], mustWork = TRUE)
setwd(PKG_DIR)
as_flag <- function(x) {
  result <- as.logical(x)
  if (length(result) != 1L || is.na(result)) stop("Build flags must be TRUE or FALSE")
  result
}
BUILD_SITE <- as_flag(arg_list[[2L]])
PUBLISH_SITE <- as_flag(arg_list[[3L]])
INCLUDE_KEYWORDS <- as_flag(arg_list[[4L]])
SPLIT_REFERENCE_INDEX <- as_flag(arg_list[[5L]])
if (!BUILD_SITE) {
  if (PUBLISH_SITE) stop("Publishing requires BUILD_SITE = TRUE")
} else {
  library(pkgdown)
  source(file.path(PKG_DIR, "R", "checks-assert.R"))
  source(file.path(PKG_DIR, "pkgdown", "search-box-utils.R"))
  source(file.path(PKG_DIR, "pkgdown", "split-index-utils.R"))
  source(file.path(PKG_DIR, "pkgdown", "deploy-built-site.R"))
  check_pkg_installed("yaml")
  if (!SPLIT_REFERENCE_INDEX) {
    stop("The configured navbar requires SPLIT_REFERENCE_INDEX = TRUE")
  }
  config <- yaml::read_yaml(file.path(PKG_DIR, "_pkgdown.yml"))
  destination <- config$destination
  if (is.null(destination)) destination <- "docs"
  check_object_type(destination, "character")
  check_vector_length(destination, 1L)
  check_non_missing_value(destination)
  if (!nzchar(destination)) stop("The site destination must not be empty")
  if (!grepl("^(/|[A-Za-z]:|~)", destination)) destination <- file.path(PKG_DIR, destination)
  SITE_DIR <- normalizePath(path.expand(destination), mustWork = FALSE)
  pkgdown::clean_site(pkg = PKG_DIR)
  pkgdown::check_pkgdown(pkg = PKG_DIR)
  if (INCLUDE_KEYWORDS) {
    append_pkg_keywords(
      pkg_dir = PKG_DIR,
      tag_codes = list_tag_codes(),
      filter_js_path = file.path(PKG_DIR, "pkgdown", "hold_extra.js"),
      output_js_path = file.path(PKG_DIR, "pkgdown", "extra.js")
    )
  }
  pkgdown::build_site(
    pkg = PKG_DIR,
    override = list(destination = SITE_DIR),
    devel = TRUE,
    preview = FALSE
  )
  split_reference_index(
    pkg_dir = PKG_DIR,
    site_dir = SITE_DIR,
    index_group_list = list_index_section_group(),
    keep_as_title = TRUE
  )
  validate_built_site(SITE_DIR)
  if (PUBLISH_SITE) deploy_built_site(site_dir = SITE_DIR, pkg_dir = PKG_DIR)
}
