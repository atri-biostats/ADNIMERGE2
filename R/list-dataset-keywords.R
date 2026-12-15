# List dataset by keywords from a package ----
#' @title List package dataset grouped by keywords
#' @description Function to list all available dataset from a package, and
#'              grouped them by keywords.
#' @param pkg A character vector of package name if `pkg_dir` argument is missing. Default: "ADNIMERGE2".
#' @param pkg_dir Package directory if `pkg` argument is missing. Default: `NULL`.
#' @inheritParams tools::Rd_db
#' @return A data.frame with the following columns:
#'   + `package`: Package name
#'   + `data_name`: Dataset name
#'   + `data_label`: Dataset description/label
#'   + `keyword`: Keywords
#'   + `keyword_label`: Keyword label
#'   + `keyword_description`: Description of keywords
#'   + `group_code`: Dataset grouping code
#'   + `group_label`: Mapping label for `group_code`
#'
#' Note that the output data.frame will be a long format by `data_name` and `keyword`.
#' The last four columns are **only** available if [ADNIMERGE2] R package is used
#' (i.e., `pkg = "ADNIMERGE2"`).
#'
#' @examples
#' \dontrun{
#' # List all available datasets in ADNIMERGE2 R package and grouped them by keyword
#' data_list <- list_pkg_dataset_by_keyword(pkg = "ADNIMERGE2")
#' names(data_list)
#' head(data_list)
#' }
#' @seealso [list_pkg_data()]
#' @rdname list_pkg_dataset_by_keyword
#' @keywords internal utils_fun
#' @export
#' @importFrom dplyr left_join rename_with all_of filter_out if_any select
#' @importFrom assertr verify

list_pkg_dataset_by_keyword <- function(pkg = "ADNIMERGE2", pkg_dir = NULL, lib.loc = NULL) {
  check_pkg_name_dir_args(pkg_name = pkg, pkg_dir = pkg_dir)
  pkg_data <- list_pkg_data(pkg = pkg, pkg_dir = pkg_dir, lib.loc = lib.loc)
  pkg_keywords <- list_pkg_object_by_keyword(pkg = pkg, pkg_dir = pkg_dir, lib.loc = lib.loc)
  pkg_name <- get_pkg_name(pkg = pkg, pkg_dir = pkg_dir)
  use_adnimerge2 <- (pkg_name %in% "ADNIMERGE2")
  if (use_adnimerge2) {
    pkg_keywords <- pkg_keywords %>%
      dplyr::left_join(
        keywords_datadic() %>%
          dplyr::rename_with(~ paste0("keyword_", .x), dplyr::all_of(c("label", "description"))),
        by = "keyword"
      ) %>%
      assertr::verify(nrow(.) == nrow(pkg_keywords))
  }
  join_cols <- c("package" = "package", "data_name" = "object_name")
  pkg_data <- pkg_data %>%
    dplyr::left_join(pkg_keywords, by = join_cols)
  last_cols <- c(
    "package", "data_name", "data_label",
    "keyword", "keyword_label", "keyword_description",
    "group_code", "group_label"
  )
  if (use_adnimerge2) {
    skip_keywords <- c("adnigo2", "adni123", "datasets")
    pkg_data <- pkg_data %>%
      dplyr::filter_out(dplyr::if_any(dplyr::all_of("keyword"), ~ .x %in% skip_keywords)) %>%
      assert_non_missing(starts_with("keyword_"))
  } else {
    exc_cols <- c("keyword_label", "keyword_description", "group_code", "group_label")
    last_cols <- last_cols[!last_cols %in% exc_cols]
  }
  pkg_data <- pkg_data %>%
    dplyr::select(dplyr::all_of(last_cols))
  return(pkg_data)
}

# Get package object with Rd metadata/ keywords -----
#' @title Get package object by *Rd* metadata topics
#' @param pkg A character vector of package name if `pkg_dir` argument is missing.
#' @param pkg_dir Package directory if `pkg` argument is missing.
#' @param metadata A character vectors of metadata/topics that are extracted from `Rd` file.
#' @inheritParams tools::Rd_db
#' @param ... Arguments that passes through [list_pkg_object_by_rd()]
#' @return A data.frame with the following columns:
#'   + `package`: Package name
#'   + `object_name`: Object name in the package `pkg`
#'   + `metadata`: Metadata/topics name. Only applicable if [list_pkg_object_by_rd()] is used.
#'   + `value`: Metadata/topics value. Only applicable if [list_pkg_object_by_rd()] is used.
#'   + `keyword`: List of keywords. Only applicable if [list_pkg_object_by_keyword()] is used
#'
#' Note that the output data.frame will be a long format across `object_name`,
#' `metadata` and/or `keyword`.
#'
#' @seealso [list_pkg_data()]
#' @name get_package_object
#' @keywords internal
NULL

## With keywords ----
#' @rdname get_package_object
#' @name list_pkg_object_by_keyword
#' @examples
#' \dontrun{
#' # To list ADNIMERGE2 R package objects by keywords
#' keywords <- list_pkg_object_by_keyword(pkg = "ADNIMERGE2")
#' keywords <- list_pkg_object_by_keyword(pkg = NULL, pkg_dir = "./")
#' }
#' @importFrom dplyr rename all_of select
list_pkg_object_by_keyword <- function(pkg = NULL, pkg_dir = NULL, ...) {
  keywords <- list_pkg_object_by_rd(pkg = pkg, pkg_dir = pkg_dir, metadata = "keyword", ...)
  last_cols <- c("package", "object_name", "value")
  names(last_cols) <- c("package", "object_name", "keyword")
  keywords <- keywords %>%
    dplyr::rename(dplyr::all_of(last_cols)) %>%
    dplyr::select(dplyr::all_of(names(last_cols)))
  return(keywords)
}

## With multiple `Rd` metadata ----
#' @rdname get_package_object
#' @name list_pkg_object_by_rd
#' @examples
#' \dontrun{
#' # Suppose to list objects in ANDIMERGE2 R package by keywords and concepts
#' metadata_list <- list_pkg_object_by_rd(pkg = "ADNIMERGE2", metadata = c("keyword", "concept"))
#' metadata_list <- list_pkg_object_by_rd(pkg_dir = "./", metadata = c("keyword", "concept"))
#' }
#' @importFrom tibble as_tibble_col
#' @importFrom dplyr bind_rows select all_of
list_pkg_object_by_rd <- function(pkg = NULL, pkg_dir = NULL, metadata, lib.loc = NULL) {
  check_pkg_name_dir_args(pkg_name = pkg, pkg_dir = pkg_dir)
  pkg_db <- read_pkg_db(pkg_name = pkg, pkg_dir = pkg_dir, lib.loc = lib.loc)
  pkg_name <- get_pkg_name(pkg = pkg, pkg_dir = pkg_dir)
  rd_data_list <- lapply(metadata, function(cur) {
    obj <- lapply(pkg_db, tools:::.Rd_get_metadata, cur)
    obj <- lapply(obj, tibble::as_tibble_col, "value")
    obj <- dplyr::bind_rows(obj, .id = "object_name")
    obj$object_name <- gsub("\\.Rd$", "", obj$object_name)
    return(obj)
  })
  names(rd_data_list) <- metadata
  rd_data <- dplyr::bind_rows(rd_data_list, .id = "metadata")
  rd_data$package <- pkg_name
  rd_data <- rd_data %>%
    dplyr::select(dplyr::all_of(c("package", "object_name", "metadata", "value")))
  return(rd_data)
}

# Utils ----
#' @noRd
read_pkg_db <- function(pkg_name = NULL, pkg_dir = NULL, lib.loc = NULL) {
  # Prioritize and how to check
  if (!is.null(pkg_dir)) {
    output_db <- tools::Rd_db(dir = pkg_dir, lib.loc = lib.loc)
  }
  if (!is.null(pkg_name)) {
    check_object_type(pkg_name, "character")
    check_vector_length(pkg_name, 1)
    check_pkg_installed(pkg_name)
    output_db <- tools::Rd_db(package = pkg_name, lib.loc = lib.loc)
  }
  return(output_db)
}

#' @noRd
check_pkg_name_dir_args <- function(pkg_name = NULL, pkg_dir = NULL) {
  if (is.null(pkg_name) && is.null(pkg_dir)) {
    cli::cli_abort(
      message = c(
        "x" = "Found missing value in both {.var pkg_name} and {.var pkg_dir} args. \n",
        "i" = "Please specify none missing value to only one argument."
      )
    )
  }
  if (!is.null(pkg_name) && !is.null(pkg_dir)) {
    cli::cli_abort(
      message = c(
        "x" = "Found none missing value in both {.var pkg_name} and {.var pkg_dir} args. \n",
        "i" = "Please specify none missing value to only one argument."
      )
    )
  }
  if (!is.null(pkg_dir)) {
    check_dir_exist(pkg_dir)
  }
  invisible(TRUE)
}

#' @noRd
get_pkg_name <- function(pkg = NULL, pkg_dir = NULL) {
  if (is.null(pkg) && is.null(pkg_dir)) {
    cli::cli_abort(
      message = c(
        "x" = "Found missing value in both {.var pkg} and {.var pkg_dir} args. \n",
        "i" = "Please specify none missing value to only one argument."
      )
    )
  }
  if (!is.null(pkg)) {
    pkg_name <- pkg_name
  }
  if (!is.null(pkg_dir)) {
    pkg_db <- tools::Rd_db(dir = pkg_dir)
    pkg_rd <- grep("-package\\.Rd$", names(pkg_db), value = TRUE)
    pkg_name <- sub("-package\\.Rd$", "", pkg_rd)
  }
  return(pkg_name)
}
