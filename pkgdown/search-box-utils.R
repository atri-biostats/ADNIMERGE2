#' @title List Roxygen2 Tag Values
#' @description
#'  Function to list searchable keywords from a package help page based on a
#'  provided roxygen2 tag codes.
#' @param pkg_dir Package project directory path. Default: '.'
#' @param tag_codes List of roxygen2 tag codes, Default: c("alias", "concept", "keyword", "family")
#' @param as_json A Boolean value whether to create a JSON object.
#'                The default value is `FALSE` which generate a named list object.
#' @return A named list object by default. Otherwise, a JSON object.
#' @rdname list_pkg_rd_values
list_pkg_rd_values <- function(
  pkg_dir = ".",
  tag_codes = c("alias", "concept", "keyword", "family"),
  as_json = FALSE
) {
  require(tools)
  require(cli)
  require(jsonlite)
  check_object_type(pkg_dir, "character")
  check_object_type(tag_codes, "character")
  check_object_type(as_json, "logical")
  check_dir_exist(pkg_dir)
  skip_keywords <- function(x) {
    x <- x[!x %in% c("internal", "undefined_phase")]
    return(x)
  }
  extra_rd <- function(rd, x) unlist(tools:::.Rd_get_metadata(rd, x))
  pkg_db <- tools::Rd_db(dir = pkg_dir)
  search_wl <- lapply(pkg_db, function(rd) {
    rd_list <- lapply(tag_codes, function(z) {
      cur_value <- tolower(extra_rd(rd, z))
      cur_value <- if (z == "keyword") {
        skip_keywords(cur_value)
      } else {
        cur_value
      }
      return(cur_value)
    })
    rd_list <- paste0(unlist(rd_list), collapse = " ")
    return(rd_list)
  })
  names(search_wl) <- gsub("\\.Rd$", "", names(pkg_db))
  if (as_json) {
    sw_json <- jsonlite::toJSON(search_wl, auto_unbox = TRUE)
    result <- sw_json
  } else {
    result <- search_wl
  }
  return(result)
}

#' @noRd
list_tag_codes <- function() {
  return(c("alias", "concept", "keyword", "family"))
}

# Insert searchable keywords from a package directory
#' @title Insert Searchable Keywords
#' @description
#'  Function to list searchable keywords from a package help page based on a
#'  provided roxygen2 tag codes and create a search filter box in the Reference
#'  page of a package website.
#' @inherit list_pkg_rd_values
#' @param filter_js_path File path that contains JSON script to insert a search filter box, Default: './pkgdown/filter.js'
#' @param output_js_path Output file that append a list of searchable keywords with exist filter box JSON file `filter_js_path`, Default: './pkgdown/extra.js'
#' @return Write a JSON file and return invisible Boolean value.
#' @rdname append_pkg_keywords
append_pkg_keywords <- function(
  pkg_dir = ".",
  tag_codes = c("alias", "concept", "keyword", "family"),
  filter_js_path = "./pkgdown/filter.js",
  output_js_path = "./pkgdown/extra.js"
) {
  require(cli)
  check_object_type(filter_js_path, "character")
  check_object_type(output_js_path, "character")
  check_file_exist(filter_js_path)
  check_json_file_ext(filter_js_path)
  check_json_file_ext(output_js_path)
  sw_json <- list_pkg_rd_values(
    pkg_dir = pkg_dir,
    tag_codes = tag_codes,
    as_json = TRUE
  )
  sw_json <- paste0("window.OBJ_KEYWORDS = ", sw_json, ";")
  concat_js <- c(sw_json, readLines(filter_js_path))
  if (file.exists(output_js_path)) {
    cli_alert_warning("Deleting {.file {output_js_path}} file to update content!")
    unlink(output_js_path, recursive = TRUE)
  }
  cli_alert_info("Saving a list of searchable keywords in {.file {output_js_path}} as JSON")
  writeLines(concat_js, output_js_path)
  invisible(TRUE)
}


#' @noRd
check_json_file_ext <- function(x) {
  cur_ext <- tools::file_ext(x)
  if (!cur_ext %in% "js") {
    cli::cli_abort(
      message = c(
        "{.var {x}} arg must be a js file. \n ",
        "The current file extension is {.val {cur_ext}}."
      )
    )
  }
  invisible(x)
}
