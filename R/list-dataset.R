# List of required datasets for ADNIMERGE2 ----
#' @title List of dataset required to replicate [ADNIMERGE2] package
#'
#' @description
#'  This function list datasets that are required and to be downloaded
#'  from ADNI data-sharing platform in order to replicate
#'  [ADNIMERGE2] R data package.
#'
#' @param use_type Usage of dataset either `article` or `prep_script`
#'
#'  + **article**: To list raw data files that are used in [ADNIMERGE2] vignettes
#'
#'  + **prep_script**: To list raw data files that are used during data preparation stage prior to the [ADNIMERGE2] R package build
#'
#' @param add_url_link A Boolean value to add an URL link of corresponding source file
#'
#' @return A data.frame with the following columns:
#'  \itemize{
#'   \item `data_code` Dataset code
#'   \item `label` Dataset label/description
#'   \item `use_prep_script` Indicator if the raw dataset is used in the data-wrangling stage prior to the actual package build
#'   \item `script_list` List of data wrangling script names
#'   \item `use_article` Indicator if the raw dataset is used in article/vignette
#'   \item `article_list` List of articles/vignettes
#'   \item `source_derived_data` Derived dataset name
#'  }
#'
#' @examples
#' \dontrun{
#' library(dplyr)
#'
#' # To list datasets that are used during data wrangling steps prior to package build
#' get_required_dataset_list(
#'   use_type = "prep_script",
#'   add_url_link = FALSE
#' )
#'
#' # To list datasets that are required to replicate ADNIMERGE2 R package including vignettes
#' get_required_dataset_list(
#'   use_type = "article",
#'   add_url_link = FALSE
#' )
#' }
#'
#' @rdname get_required_dataset_list
#' @keywords internal
#' @family ADNIMERGE2 required datasets
#' @importFrom rlang arg_match0
#' @importFrom dplyr bind_rows select filter if_all all_of
#' @importFrom tibble as_tibble

get_required_dataset_list <- function(use_type, add_url_link = FALSE) {
  rlang::arg_match0(arg = use_type, values = c("prep_script", "article"))
  check_object_type(add_url_link, "logical")
  pkg_url <- paste0("https://atri-biostats.github.io/ADNIMERGE2")
  # Build scripts are only available in the GitHub repository
  github_url <- paste0("https://github.com/atri-biostats/ADNIMERGE2")

  if (add_url_link) {
    derived_data_artc <- paste0("<a href='", paste0(pkg_url, "/articles/ADNIMERGE2-Derived-Data.html"), "' target='_blank'>ADNIMERGE2 Derived Data</a>")
    prep_url <- paste0("<a href='", paste0(github_url, "/blob/main/data-raw/data-prep.R"), "' target='_blank'>data-prep.R</a>")
    prep_recode_url <- paste0("<a href='", paste0(github_url, "/blob/main/data-raw/data-prep-recode.R"), "' target='_blank'>data-prep-recode.R</a>")
    document_url <- paste0("<a href='", paste0(github_url, "/blob/main/tools/document.R"), "' target='_blank'>document.R</a>")
    pacc_input_url <- paste0("<a href='", paste0(github_url, "/blob/main/tools/generate-pacc-input-data.R"), "' target='_blank'>generate-pacc-input-data.R</a>")
  } else {
    derived_data_artc <- "ADNIMERGE2-Derived-Data"
    prep_url <- "data-prep.R"
    prep_recode_url <- "data-prep-recode.R"
    document_url <- "document.R"
    pacc_input_url <- "generate-pacc-input-data.R"
  }

  order_cols <- c(
    "data_code", "label", "use_prep_script", "script_list",
    "use_article", "article_list", "source_derived_data"
  )
  pkg_data_list <- bind_rows(
    c(
      data_code = "REGISTRY",
      label = "Registry",
      article_list = derived_data_artc,
      source_derived_data = "DM, NV",
      use_article = TRUE
    ),
    c(
      data_code = "STUDYSUM",
      label = "Study Visits Summary in ADNI3 & ADNI4 Study Phases",
      article_list = derived_data_artc,
      use_article = TRUE,
      source_derived_data = "DM"
    ),
    c(
      data_code = "DATADIC",
      label = "Data dictionary",
      article_list = derived_data_artc,
      script_list = paste0(c(prep_url, prep_recode_url, document_url), collapse = ", "),
      source_derived_data = "SC",
      use_prep_script = TRUE,
      use_article = TRUE
    ),
    c(
      data_code = "VISITS",
      label = "Study Level Visit Data Dictionary",
      article_list = derived_data_artc,
      use_article = TRUE
    ),
    c(
      data_code = "ROSTER",
      label = "Roster",
      article_list = derived_data_artc,
      source_derived_data = "DM",
      use_article = TRUE
    ),
    c(
      data_code = "PTDEMOG",
      label = "Participant Demographic Information",
      article_list = derived_data_artc,
      source_derived_data = "DM, SC",
      use_article = TRUE
    ),
    c(
      data_code = "RECADV",
      label = "Adverse Events Log Information in ADNI1, ADNI-GO and ADNI2 Study Phases",
      article_list = derived_data_artc,
      source_derived_data = "DM, AE",
      use_article = TRUE
    ),
    c(
      data_code = "ADVERSE",
      label = "Adverse Events Log Information in ADNI3 & ADNI4 Study Phases",
      article_list = derived_data_artc,
      source_derived_data = "DM, AE",
      use_article = TRUE
    ),
    c(
      data_code = "ADI",
      label = "Area Deprivation Index Score",
      article_list = derived_data_artc,
      source_derived_data = "SC",
      use_article = TRUE
    ),
    c(
      data_code = "RURALITY",
      label = "Rurality \u2013 RUCA & RUCC",
      article_list = derived_data_artc,
      source_derived_data = "SC",
      use_article = TRUE
    ),
    c(
      data_code = "ADAS",
      label = "ADAS-Cognitive Behavior",
      article_list = derived_data_artc,
      source_derived_data = "QS, PACC",
      script_list = pacc_input_url,
      use_article = TRUE,
      use_prep_script = TRUE
    ),
    c(
      data_code = "CDR",
      label = "Clinical Dementia Rating",
      article_list = derived_data_artc,
      source_derived_data = "QS",
      use_article = TRUE
    ),
    c(
      data_code = "ECOGPT",
      label = "Everyday Cognition - Participant Self-Report",
      article_list = derived_data_artc,
      source_derived_data = "QS",
      use_article = TRUE
    ),
    c(
      data_code = "ECOGSP",
      label = "Everyday Cognition - Study Partner Report",
      article_list = derived_data_artc,
      source_derived_data = "QS",
      use_article = TRUE
    ),
    c(
      data_code = "FCI",
      label = "Financial Capacity Instrument Short Form (FCI-SF)",
      article_list = derived_data_artc,
      source_derived_data = "QS",
      use_article = TRUE
    ),
    c(
      data_code = "FAQ",
      label = "Functional Assessment Questionnaire",
      article_list = derived_data_artc,
      source_derived_data = "QS",
      use_article = TRUE
    ),
    c(
      data_code = "GDSCALE",
      label = "Geriatric Depression Scale",
      article_list = derived_data_artc,
      source_derived_data = "QS",
      use_article = TRUE
    ),
    c(
      data_code = "MMSE",
      label = "Mini-Mental State Exam",
      article_list = derived_data_artc,
      source_derived_data = "QS, PACC",
      script_list = pacc_input_url,
      use_article = TRUE,
      use_prep_script = TRUE
    ),
    c(
      data_code = "MOCA",
      label = "Montreal Cognitive Assessment",
      article_list = derived_data_artc,
      source_derived_data = "QS",
      use_article = TRUE
    ),
    c(
      data_code = "NPI",
      label = "Neuropsychiatric Inventory",
      article_list = derived_data_artc,
      source_derived_data = "QS",
      use_article = TRUE
    ),
    c(
      data_code = "NPIQ",
      label = "Neuropsychiatric Inventory Q",
      article_list = derived_data_artc,
      source_derived_data = "QS",
      use_article = TRUE
    ),
    c(
      data_code = "NEUROBAT",
      label = "Neuropsychological Battery",
      article_list = derived_data_artc,
      source_derived_data = "QS, PACC",
      script_list = pacc_input_url,
      use_article = TRUE,
      use_prep_script = TRUE
    ),
    c(
      data_code = "DXSUM",
      label = "Diagnostic Summary",
      article_list = derived_data_artc,
      source_derived_data = "RS",
      use_article = TRUE
    ),
    c(
      data_code = "UCBERKELEYFDG_8mm",
      label = "UC Berkeley - FDG analysis",
      article_list = derived_data_artc,
      source_derived_data = "NV",
      use_article = TRUE
    ),
    c(
      data_code = "PIBPETSUVR",
      label = "U Pitt PIB PET Analysis",
      article_list = derived_data_artc,
      source_derived_data = "NV",
      use_article = TRUE
    ),
    c(
      data_code = "AMYREAD",
      label = "Amyloid PET Read",
      article_list = derived_data_artc,
      source_derived_data = "NV",
      use_article = TRUE
    ),
    c(
      data_code = "AMYQC",
      label = "Amyloid PET QC",
      article_list = derived_data_artc,
      source_derived_data = "NV",
      use_article = TRUE
    ),
    c(
      data_code = "AV45QC",
      label = "AV-45 PET QC Tracking",
      article_list = derived_data_artc,
      source_derived_data = "NV",
      use_article = TRUE
    ),
    c(
      data_code = "PETQC",
      label = "PET QC Tracking",
      article_list = derived_data_artc,
      source_derived_data = "NV",
      use_article = TRUE
    ),
    c(
      data_code = "TAUQC",
      label = "Tau AV-1451 PET QC",
      article_list = derived_data_artc,
      source_derived_data = "NV",
      use_article = TRUE
    ),
    c(
      data_code = "PIBQC",
      label = "PIB QC Tracking",
      article_list = derived_data_artc,
      source_derived_data = "NV",
      use_article = TRUE
    ),
    c(
      data_code = "UCBERKELEY_AMY_6MM",
      label = "UC Berkeley - Amyloid PET 6mm Res analysis",
      article_list = derived_data_artc,
      source_derived_data = "NV",
      use_article = TRUE
    ),
    c(
      data_code = "UCBERKELEY_TAU_6MM",
      label = "UC Berkeley - Tau PET 6mm Res analysis",
      article_list = derived_data_artc,
      source_derived_data = "NV",
      use_article = TRUE
    ),
    c(
      data_code = "UCBERKELEY_TAUPVC_6MM",
      label = "UC Berkeley - Tau PET PVC 6mm Res analysis",
      article_list = derived_data_artc,
      source_derived_data = "NV",
      use_article = TRUE
    ),
    c(
      data_code = "LABDATA",
      label = "Laboratory Data for ADNI1, ADNIGO, and ADNI2 Study Phases",
      article_list = derived_data_artc,
      source_derived_data = "LB",
      use_article = TRUE
    ),
    c(
      data_code = "URMC_LABDATA",
      label = "Laboratory Data for ADNI3, and ADNI4 Study Phases",
      article_list = derived_data_artc,
      source_derived_data = "LB",
      use_article = TRUE
    ),
    c(
      data_code = "BIOMARK",
      label = "Biomarker Samples",
      article_list = derived_data_artc,
      source_derived_data = "LB",
      use_article = TRUE
    ),
    c(
      data_code = "UPENNBIOMK_ROCHE_ELECSYS",
      label = "UPENN CSF Biomarkers Elecsys [ADNI1,GO,2,3]",
      article_list = derived_data_artc,
      source_derived_data = "LB",
      use_article = TRUE
    ),
    c(
      data_code = "UPENNBIOMK_MASTER",
      label = "UPENN CSF Biomarker Master Alzbio3 (BATCH1-8)",
      article_list = derived_data_artc,
      source_derived_data = "LB",
      use_article = TRUE
    ),
    c(
      data_code = "UPENN_PLASMA_FUJIREBIO_QUANTERIX",
      label = "UPENN - Plasma Biomarkers measured by Fujirebio & Quanterix",
      article_list = derived_data_artc,
      source_derived_data = "LB",
      use_article = TRUE
    ),
    c(
      data_code = "C2N_PRECIVITYAD2_PLASMA",
      label = "C2N Diagnostics - PrecivityAD2 Blood Test Results",
      article_list = derived_data_artc,
      source_derived_data = "LB",
      use_article = TRUE
    ),
    c(
      data_code = "APOERES",
      label = "ApoE Genotyping - Results",
      article_list = derived_data_artc,
      source_derived_data = "GF",
      use_article = TRUE
    ),
    c(
      data_code = "VITALS",
      label = "AV-45 Pre and Post Injection Vitals",
      article_list = derived_data_artc,
      source_derived_data = "VS",
      use_article = TRUE
    )
  ) %>%
    select(all_of(order_cols))

  list_col <- ifelse(use_type == "prep_script", "script_list", "article_list")
  use_col <- ifelse(use_type == "prep_script", "use_prep_script", "use_article")

  pkg_data_list <- pkg_data_list %>%
    as_tibble() %>%
    filter(if_all(all_of(use_col), ~ .x == TRUE)) %>%
    {
      if (nrow(.) > 0) {
        assert_non_missing(., all_of(list_col))
      } else {
        (.)
      }
    }

  return(pkg_data_list)
}


# List pacc datasets ----
#' @title List required datasets to replicate [PACC] data
#' @description
#' Function to list all datasets that are required to generate/replicate [PACC] scores data
#' @return A data.frame with three columns
#' \itemize{
#'  \item `TBLNAME` Dataset code
#'  \item `CRFNAME` Dataset label
#'  \item `TEXT` Description
#'  }
#' @examples
#' \dontrun{
#' list_pacc_dataset()
#' }
#' @rdname list_pacc_dataset
#' @importFrom dplyr bind_rows
#' @keywords internal
list_pacc_dataset <- function() {
  pacc_data_list <- dplyr::bind_rows(
    c(
      TBLNAME = "ADAS",
      CRFNAME = "ADAS-Cognitive Behavior",
      TEXT = "Includes the Delayed Recall (ADAS-Cog Q4) score"
    ),
    c(
      TBLNAME = "MMSE",
      CRFNAME = "Mini Mental State Exam",
      TEXT = "Includes the total MMSE score"
    ),
    c(
      TBLNAME = "NEUROBAT",
      CRFNAME = "Neuropsychological Battery",
      TEXT = paste0(
        "Includes Digit Symbol Substitution Test score, ",
        "Logical Memory IIa Delayed Recall score and ",
        "Trails B score"
      )
    ),
    c(
      TBLNAME = "REGISTRY",
      CRFNAME = "Registry",
      TEXT = "Used as the main source to identify enrollment date"
    ),
    c(
      TBLNAME = "DXSUM",
      CRFNAME = "Diagnostic Summary",
      TEXT = "Used to identify screen/baseline diagnostics status"
    ),
    c(
      TBLNAME = "DATADIC",
      CRFNAME = "Data dictionary",
      TEXT = "Used to map coded variables during data preparation workflow"
    )
  )
  return(pacc_data_list)
}


# List dataset name from R package ------
#' @title List of dataset name(s) from a package
#' @param pkg A character vector of package name if `pkg_dir` argument is missing.
#' @param pkg_dir Package directory if `pkg` argument is missing.
#' @inheritParams utils::data
#' @return A data.frame with 3 columns:
#'   + `package`: Package name
#'   + `data_name`: Dataset name
#'   + `data_label`: Dataset label/description
#' @examples
#' \dontrun{
#' # Suppose to list all available datasets in ADNIMERGE2 R data package
#' require(rlang)
#' list_pkg_data(pkg = "ADNIMERGE2")
#' list_pkg_data(pkg = NULL, pkg_dir = "./")
#' }
#' @seealso [get_package_object()]
#' @rdname list_pkg_data
#' @keywords internal
#' @export
#' @importFrom dplyr tibble select as_tibble all_of

list_pkg_data <- function(pkg = NULL, pkg_dir = NULL, lib.loc = NULL) {
  check_pkg_name_dir_args(pkg_name = pkg, pkg_dir = pkg_dir)
  pkg_name <- get_pkg_name(pkg = pkg, pkg_dir = pkg_dir)
  if (!is.null(pkg)) {
    check_object_type(pkg, "character")
    check_vector_length(pkg, 1)
    check_pkg_installed(pkg)
    new_env <- new.env()
    pkg_data <- utils::data(package = pkg, envir = new_env, lib.loc = lib.loc)$results
    last_cols <- c("Package", "Item", "Title")
    names(last_cols) <- c("package", "data_name", "data_label")
  }
  if (!is.null(pkg_dir)) {
    pkg_data <- list_data_from_pkg_dir(dir = pkg_dir)
    last_cols <- c("package", "data_name", "data_label")
    names(last_cols) <- c("package", "data_name", "data_label")
  }
  if (nrow(pkg_data) == 0) {
    pkg_data <- dplyr::tibble(
      package = pkg_name,
      data_code = NA_character_,
      data_label = NA_character_
    ) %>%
      dplyr::select(all_of(names(last_cols)))
  } else {
    pkg_data <- dplyr::as_tibble(pkg_data) %>%
      dplyr::select(dplyr::all_of(last_cols))
  }
  return(pkg_data)
}

#' @noRd
list_data_from_pkg_dir <- function(dir) {
  pkg_name <- get_pkg_name(pkg = NULL, pkg_dir = dir)
  pkg_db <- tools::Rd_db(dir = dir)
  filter_docType_rd <- function(rd_list) {
    status <- lapply(rd_list, function(rd) {
      rd_attr <- attributes(rd)
      (rd_attr$meta$docType == "data")
    })
    status <- unlist(status)
    status <- status[unname(status) == TRUE]
    rd_list <- rd_list[names(status)]
    return(rd_list)
  }
  extract_name_title_tag <- function(rd_list) {
    data_rds_list <- lapply(rd_list, function(rd) {
      get_tag <- function(tag_name) {
        matches <- Filter(function(x) attr(x, "Rd_tag") == tag_name, rd)
        if (length(matches) > 0) paste(unlist(matches[[1]]), collapse = "") else NA_character_
      }
      data.frame(
        data_name = trimws(get_tag("\\name")),
        data_label = trimws(get_tag("\\title")),
        stringsAsFactors = FALSE
      )
    })
    return(data_rds_list)
  }
  data_rds <- filter_docType_rd(rd_list = pkg_db)
  if (length(data_rds) > 0) {
    pkg_data <- do.call(rbind, extract_name_title_tag(rd_list = data_rds))
    pkg_data$package <- pkg_name
    pkg_data <- dplyr::as_tibble(pkg_data) %>%
      dplyr::select(all_of(c("package", "data_name", "data_label")))
  } else {
    pkg_data <- dplyr::tibble(
      package = NA_character_,
      data_name = NA_character_,
      data_label = NA_character_
    ) %>%
      stats::na.omit()
  }
  return(pkg_data)
}

# List ADNIMERGE2 dataset -----
#' @title List datasets in [ADNIMERGE2] R package
#' @inherit list_pkg_dataset_by_keyword return
#' @details
#'  A set of dataset can also be searched by typing a specific keyword/pattern
#'  such as `??KEYWORD`, `help.search(keyword)` or `help.search(KEYWORD)`
#'  in R console.
#'
#'  For examples, type `??ASSESSMENTS` or
#'  `help.search(pattern = "ASSESSMENTS", fields = "concept", package = "ADNIMERGE2")`
#'  in R console to list cognitive, clinical or functional assessment datasets
#'  that are collected in ADNI study.
#'
#' @examples
#' \dontrun{
#' list_adnimerge2_data()
#'
#' # Equivalent to
#' list_pkg_dataset_by_keyword(pkg = "ADNIMERGE2", lib.loc = NULL)
#'
#' # Or directly from a package directory during package build
#' list_adnimerge2_data(pkg = NULL, pkg_dir = "./")
#' }
#' @rdname list_adnimerge2_data
#' @keywords internal
#' @export
list_adnimerge2_data <- function(pkg = "ADNIMERGE2", pkg_dir = NULL) {
  pkg_name <- get_pkg_name(pkg = pkg, pkg_dir = pkg_dir)
  if (!pkg_name %in% "ADNIMERGE2") {
    cli::cli_abort(
      message = c(
        "x" = "Found different package name other than {.val ADNIMERGE2}. \n",
        "i" = "Please either specify {.val ADNIMERGE2} as package name in {.var pkg} or actual package root in {.var pkg_dir} arg."
      )
    )
  }
  pkg_data <- list_pkg_dataset_by_keyword(pkg = pkg, pkg_dir = pkg_dir, lib.loc = NULL)
  return(pkg_data)
}

# Utils ----
#' @title Concatenate Dataset URL Link
#' @param .data A data.frame
#' @param var_name Character vector of variable name
#' @return A data.frame with appended URL link to the dataset reference page of `ADNIMERGE2` website in html format.
#' @examples
#' \dontrun{
#' library(dplyr)
#' test_data <- get_required_dataset_list(
#'   use_type = "article",
#'   add_url_link = TRUE
#' )
#' test_data <- concat_dataset_url(
#'   .data = test_data,
#'   var_name = "data_code"
#' )
#' }
#' @rdname concat_dataset_url
#' @keywords internal
#' @family ADNIMERGE2 required datasets
#' @importFrom dplyr mutate across all_of

concat_dataset_url <- function(.data, var_name) {
  pkg_ref_url <- "https://atri-biostats.github.io/ADNIMERGE2/reference/"
  .data <- .data %>%
    mutate(across(all_of(var_name), ~ paste0("<a href='", pkg_ref_url, .x, ".html' target='_blank'>", .x, "</a>")))
  return(.data)
}
