#' @title Generate [ADNIMERGE2] data keywords data dictionary
#' @description
#'  Function to generate data dictionary of keywords that are related [ADNIMERGE2] data.
#' @return A data.frame with 3 variables:
#'   + `keyword`: Keyword code in lowercase format
#'   + `label`: Short label for keywords
#'   + `description`: Description for keywords
#'   + `group_code`: Grouping code
#'   + `group_label`: Mapping label for group code
#' @examples
#' \dontrun{
#' keywords_datadic()
#' }
#' @seealso [list_pkg_object_by_keyword()]
#' @rdname keywords_datadic
#' @keywords internal
#' @importFrom dplyr tibble select all_of
keywords_datadic <- function() {
  # By study phase
  rawdata_by_phase <- dplyr::bind_rows(
    c(
      keyword = "adni1",
      label = "ADNI1 Study Phase",
      description = "Datasets with records that were collected in ADNI1 study phase"
    ),
    c(
      keyword = "adnigo",
      label = "ADNIGO Study Phase",
      description = "Datasets with records that were collected in ADNIGO study phase"
    ),
    c(
      keyword = "adni2",
      label = "ADNI2 Study Phase",
      description = "Datasets with records that were collected in ADNI2 study phase"
    ),
    c(
      keyword = "adni3",
      label = "ADNI3 Study Phase",
      description = "Datasets with records that were collected in ADNI3 study phase"
    ),
    c(
      keyword = "adni4",
      label = "ADNI4 Study Phase",
      description = "Datasets with records that were collected in ADNI4 study phase"
    ),
    c(
      keyword = "team",
      label = "TEAM-ADNI Study Phase",
      description = "Datasets with records that were collected in TEAM-ADNI study phase"
    ),
    c(
      keyword = "undefined_phase",
      label = "Undefined Study Phase",
      description = paste0(
        "Datasets with records that were collected during any of the ",
        "ADNI study phases/protocol or any derived datasets that are shared by ",
        "either PIs or study group. ",
        "Note that these datasets may required a manual phase identification."
      )
    )
  ) %>%
    dplyr::mutate(
      group_code = "rawdata_study_phase",
      group_label = "ADNI Raw Datasets - By Study Protocol/Phase"
    )


  # By file location
  rawdata_by_filepath <- dplyr::bind_rows(
    c(
      keyword = "data_dict",
      label = "Data Dictionary",
      description = ""
    ),
    c(
      keyword = "subject_characteristics",
      label = "Subject Characteristics",
      description = "Includes subject demographics, and family history"
    ),
    c(
      keyword = "enrollment",
      label = "Enrollment",
      description = paste0(
        "Includes amyloid status, amyloid disclosure results, ",
        "and enrollment related datasets"
      )
    ),
    c(
      keyword = "medical_history",
      label = "Medical History or Initial Health Assessments",
      description = paste0(
        "Includes adverse events, concurrent medications (drugs), ",
        "medical history/ initial health assessments, and physical/neurological exams"
      )
    ),
    c(
      keyword = "assessments",
      label = "Assessments",
      description = paste0(
        "Includes clinical diagnostics summary, neuropsychological ",
        "assessment results, and non-clinical assessments such as result from ",
        "Brain Health Registry (BHR)"
      )
    ),
    c(
      keyword = "imaging",
      label = "Imaging",
      description = paste0(
        "Includes image acquisition, image analyses results, ",
        "image quality for both MRI scan and PET scan"
      )
    ),
    c(
      keyword = "biospecimen",
      label = "Biospecimen",
      description = " "
    ),
    c(
      keyword = "neuropath",
      label = "Neuropathology Results",
      description = " "
    ),
    c(
      keyword = "neuropathology_results",
      label = "Neuropathology Results",
      description = " "
    ),
    c(
      keyword = "remotely_collected_data",
      label = "Remotely Collected Datasets",
      description = "Datasets that are collected remotely as part of ADNI4 study phase"
    ),
    c(
      keyword = "adsp_phc",
      label = "ADSP Phenotype Harmonization Consortium (PHC)",
      description = "Harmonized data within the ADSP - only for ADNI"
    ),
    c(
      keyword = "adopic_analysis",
      label = "ADOPIC - MASS & MUSE Volumetrics - ADNI 1-3",
      description = paste0(
        "ADOPIC: Volumetric Analysis utilizing MASS and MUSE across ",
        " ADNI1, ADNIGO, ADNI2 and ADNI3 study phases"
      )
    ),
    c(
      keyword = "other_raw_dataset",
      label = "Other raw datasets",
      description = "Other raw datasets that may required manual categorization process"
    )
  ) %>%
    dplyr::mutate(
      group_code = "rawdata",
      group_label = "ADNI Raw Datasets"
    )

  derived_data <- dplyr::bind_rows(
    c(
      keyword = "derived_dataset",
      label = "Derived Datasets",
      description = "Derived datasets in ADNIMERGE2 R package"
    ),
    c(
      keyword = "derived",
      label = "Derived Datasets",
      description = "Derived datasets in ADNIMERGE2 R package"
    ),
    dplyr::tibble(
      keyword = c("metadata", "specs"),
      label = "Derived Metadata",
      description = paste0(
        "Derived metadata/specification in ADNIMERGE2 R package,",
        " and it was generated using metacores R package"
      )
    )
  ) %>%
    dplyr::mutate(
      group_code = "derived_data",
      group_label = "ADNI Derived Datasets"
    )

  keyword_datadic <- bind_rows(
    rawdata_by_filepath,
    rawdata_by_phase,
    derived_data
  )

  last_cols <- c("keyword", "label", "description", "group_code", "group_label")
  keyword_datadic <- keyword_datadic %>%
    dplyr::select(dplyr::all_of(last_cols)) %>%
    ADNIMERGE2::assert_uniq(dplyr::all_of("keyword")) %>%
    ADNIMERGE2::assert_non_missing(dplyr::all_of(last_cols))

  return(keyword_datadic)
}
