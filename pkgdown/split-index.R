# To split reference index pages -----

# Libraries ------
library(tidyverse)
library(rvest)
library(xml2)

# Utils ----
source(file.path(".", "pkgdown", "split-index-utils.R"))
source(file.path(".", "tools", "data-prepare-utils.R"))
source(file.path(".", "R", "checks-assert.R"))

# Input args ----
arg_list <- commandArgs(trailingOnly = TRUE)
check_arg(x = arg_list, size = 1)
PKG_DIR <- arg_list[1]
check_non_missing_value(PKG_DIR)

# Create a separated index html file -----
split_reference_index(
  pkg_dir = PKG_DIR,
  index_group_list = list_index_section_group(),
  keep_as_title = TRUE
)