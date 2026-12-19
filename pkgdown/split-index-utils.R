#' @title Split Reference Index Into Separate Section
#' @description
#'  Function to split reference page index into separate section.
#'
#' @param pkg_dir Package directory, Default: '.'
#' @param section_list Section List, Default: c("Datasets", "Functions")
#' @param keep_as_title A Boolean to keep the section name as page title, Default: TRUE
#' @return Create an index html file in for each provided section list.
#'        These index files are stored in `pkgdown/reference` directory.
#' @details
#' **NOTE** This function has not been tested out for outside this repository.
#'
#' @seealso
#'  \code{\link[rvest]{html_element}}, \code{\link[rvest]{read_html}}, \code{\link[rvest]{html_text}}
#'  \code{\link[cli]{cli_abort}}
#'  \code{\link[xml2]{xml_text}}, \code{\link[xml2]{write_xml}}
#' @rdname split_reference_index
#' @importFrom rvest html_elements read_html html_text2
#' @importFrom cli cli_abort cli_alert_info cli_alert_success
#' @importFrom xml2 xml_text write_html

split_reference_index <- function(
  pkg_dir = ".",
  index_group_list = NULL,
  keep_as_title = TRUE,
  encoding = "UTF-8",
  site_dir = file.path(pkg_dir, "docs")
) {
  check_pkg_installed(pkg = "rvest", reason = "To split reference index html")
  check_pkg_installed(pkg = "xml2", reason = "To split reference index html")
  check_pkg_installed(pkg = "cli", reason = "To split reference index html")

  index_path <- file.path(site_dir, "reference", "index.html")
  check_file_exist(index_path)
  group_list <- index_group_list
  if (!is.null(group_list)) {
    check_list_names(group_list)
  }
  check_object_type(keep_as_title, "logical")
  use_yml_check <- TRUE
  check_object_type(use_yml_check, "logical")

  # Utils function
  load_page <- function() rvest::read_html(index_path, encoding = encoding)
  split_by_section <- function(page) rvest::html_elements(page, "main#main div.section.level2")
  set_as_id <- function(x) {
    x <- gsub(" - |/", "-", x)
    x <- gsub(" ", "-", x)
    x <- tolower(x)
    return(x)
  }

  # Read html document
  html_doc <- load_page()
  secs <- split_by_section(html_doc)
  if (length(secs) == 0) {
    cli::cli_abort("Can not find sections in the reference index html {.path {index_path}}")
  }
  h2_list <- rvest::html_element(secs, xpath = "./h2")
  has_h2 <- !is.na(rvest::html_attr(h2_list, "id"))
  secs_block <- cumsum(has_h2)
  h2_ids <- rvest::html_attr(h2_list[has_h2], "id")
  title_text <- rvest::html_text(h2_list[has_h2], trim = TRUE)
  if (is.null(group_list)) group_list <- setNames(as.list(title_text), h2_ids)

  # Check for a 1 to 1 mapping between section id and title text
  id_title <- h2_ids
  names(id_title) <- title_text
  distinct_title_id <- lapply(unique(title_text), function(x) {
    if (sum(title_text == x) != 1L) {
      cli::cli_abort("Detected multiple section id for {.val {x}}")
    }
  })
  # Validate reference section title
  secs_title_text <- as.character(unlist(group_list))
  ref_yaml <- extract_ref_pkgdown_yml(pkg_dir = pkg_dir, show_title_only = TRUE)
  check_ref_section_list(ref_yaml, secs_title_text)
  non_ext_secs <- names(ref_yaml)[!names(ref_yaml) %in% secs_title_text]
  if (length(non_ext_secs) > 0) {
    cli::cli_abort(
      message = c(
        "Found section titles that are not grouped in {.var group_list}. \n ",
        "Ungrouped reference section list: {.val {non_ext_secs}}"
      )
    )
  }

  # Re-organized sections per group list. The group name is the page heading;
  # its lower-case id is used only in the file name (index-<id>.html).
  grp_titles <- trimws(names(group_list))
  names(group_list) <- set_as_id(names(group_list))
  names(grp_titles) <- names(group_list)
  grp_secs_num <- lapply(seq_along(group_list), function(g) {
    block_num <- match(group_list[[g]], title_text)
    if (anyNA(block_num)) {
      missing_titles <- group_list[[g]][is.na(block_num)]
      cli::cli_abort("Missing rendered reference sections: {.val {missing_titles}}")
    }
    block_num
  })
  names(grp_secs_num) <- names(group_list)

  # Check if there a duplicated split section?

  lapply(
    seq_along(group_list),
    function(x) {
      grp_name <- names(group_list)[x]
      grp_title <- grp_titles[[grp_name]]
      cli::cli_alert_info("Creating a single reference index for {.val {grp_name}}")
      tmp_doc <- load_page()
      h2_secs <- split_by_section(tmp_doc)
      drop_secs <- !secs_block %in% grp_secs_num[[grp_name]]
      xml2::xml_remove(h2_secs[drop_secs])
      if (keep_as_title) {
        xtitle <- rvest::html_element(tmp_doc, "head > title")
        xml2::xml_text(xtitle) <- sub("Package index", grp_title, xml2::xml_text(xtitle))
      }
      og <- rvest::html_element(tmp_doc, "meta[property='og:title']")
      if (!inherits(og, "xml_missing")) xml2::xml_set_attr(og, "content", grp_title)

      main_h1 <- rvest::html_element(tmp_doc, "main h1")
      if (!inherits(main_h1, "xml_missing")) xml2::xml_text(main_h1) <- grp_title
      # The original table of contents can link to sections removed above.
      toc_links <- rvest::html_elements(tmp_doc, "#toc a[href^='#']")
      present_ids <- rvest::html_attr(rvest::html_elements(tmp_doc, "main [id]"), "id")
      for (link in toc_links) {
        target <- sub("^#", "", rvest::html_attr(link, "href"))
        if (!target %in% present_ids) xml2::xml_remove(link)
      }

      file_name <- paste0("index-", grp_name, ".html")
      output_file <- file.path(dirname(index_path), file_name)
      xml2::write_html(x = tmp_doc, file = output_file, encoding = encoding)
      cli::cli_alert_success("Writing {.val {output_file}}")
    }
  )
  invisible(TRUE)
}

# Read pkgdown yaml ------
#' @title Extract Reference Section From  `_pkgdown.ym`
#' @param pkg_dir Package directory, Default: '.'
#' @param show_title_only A Boolean value to show only the title index in `_pkgdown.ym`
#' @return A list object
#' @rdname extract_ref_pkgdown_yml
#' @importFrom yaml read_yaml
#' @importFrom cli cli_abort
#'
extract_ref_pkgdown_yml <- function(
  pkg_dir = ".",
  show_title_only = FALSE
) {
  yml_path <- file.path(pkg_dir, "_pkgdown.yml")
  check_file_exist(yml_path)
  pkgdown_yml <- yaml::read_yaml(yml_path)
  # Check reference section
  if (!"reference" %in% names(pkgdown_yml)) {
    cli::cli_abort(
      "Can not find {.var reference} section in {.path {yml_path}}"
    )
  }
  ref_yaml <- pkgdown_yml$reference
  yml_name <- lapply(ref_yaml, function(z) z[[1]])
  yml_name <- as.character(yml_name)
  names(ref_yaml) <- yml_name
  if (show_title_only == TRUE) {
    is_title <- lapply(ref_yaml, function(z) "title" %in% names(z))
    is_title <- unlist(is_title)
    ref_yaml <- ref_yaml[is_title]
  }
  ref_yaml <- structure(ref_yaml, class = c("list", "pkgdown_yml"))
  return(ref_yaml)
}

#' @noRd
check_ref_section_list <- function(x, section_list) {
  if (inherits(x, "pkgdown_yml") == FALSE) {
    cli::cli_abort(
      paste0(
        "{.var x} must be a class of {.val pkgdown_yml} ",
        "generated using {extract_ref_pkgdown_yml} function"
      )
    )
  }
  check_object_type(section_list, "character")
  non_ext <- section_list[!section_list %in% names(x)]
  non_ext <- non_ext[!is.na(non_ext)]
  if (length(non_ext) > 0) {
    cli::cli_abort(
      c(
        "Can not find {.val {non_ext}} section{?s} in reference of {.path '_pkgdown.yml'}. \n",
        "Pre-specified reference sections: {.val {section_list}}"
      )
    )
  }
  invisible(TRUE)
}

#' @noRd
list_index_section_group <- function() {
  dataset_secs <- c(
    "ADNI Raw Datasets",
    "ADNI Raw Datasets - By Study Protocol/Phase",
    "ADNI Derived Datasets"
  )
  fun_secs <- c("ADNI Specific Functions", "Utility Functions")
  result <- list(
    "Datasets" = dataset_secs,
    "Functions" = fun_secs
  )
  return(result)
}
