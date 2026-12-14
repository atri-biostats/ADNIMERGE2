# To add search box in Reference page of a package website -----

# Libraries -----
library(tidyverse)


# Util-functions ----
source(file.path(".", "pkgdown", "search-box-utils.R"))
source(file.path(".", "tools", "data-prepare-utils.R"))
source(file.path(".", "R", "checks-assert.R"))

# Input args ----
arg_list <- commandArgs(trailingOnly = TRUE)
check_arg(x = arg_list, size = 1)
PKG_DIR <- arg_list[1]

# Create a search box and append searchable keywords -----
append_pkg_keywords(
  pkg_dir = PKG_DIR,
  tag_codes = list_tag_codes(),
  filter_js_path = file.path(PKG_DIR, "pkgdown", "hold_extra.js"),
  output_js_path = file.path(PKG_DIR, "pkgdown", "extra.js")
)
