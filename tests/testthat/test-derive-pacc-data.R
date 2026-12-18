# Synthetic validation tests; no ADNI data, Pandoc or rendering are required.

test_that("omitted and explicit sources pass the wrapper's source validation", {
  # Clone the real wrapper and stop immediately after source validation.
  # Keep the real source validator so the omitted-default regression fails
  # before this checkpoint on the uncorrected PR branch.
  run_source_probe <- function(args) {
    observed <- NULL
    validate_source <- check_pacc_data_source
    probe <- derive_pacc_data
    probe_env <- new.env(parent = environment(probe))
    probe_env$check_pacc_data_source <- function(x) {
      observed <<- x
      validate_source(x)
    }
    probe_env$check_object_type <- function(...) {
      stop("Reached validation after source selection", call. = FALSE)
    }
    environment(probe) <- probe_env
    expect_error(
      do.call(probe, args),
      "Reached validation after source selection"
    )
    observed
  }

  expect_identical(run_source_probe(list()), "ADNIMERGE2")
  expect_identical(run_source_probe(list(data_source = "ADNIMERGE2")), "ADNIMERGE2")
  expect_identical(run_source_probe(list(data_source = "EXTERNAL")), "EXTERNAL")
})

test_that("valid source values are returned by the source validator", {
  expect_identical(check_pacc_data_source("ADNIMERGE2"), "ADNIMERGE2")
  expect_identical(check_pacc_data_source("EXTERNAL"), "EXTERNAL")
})

test_that("invalid sources fail before data lookup or rendering", {
  invalid_sources <- list(
    c("ADNIMERGE2", "EXTERNAL"),
    c("EXTERNAL", "EXTERNAL"),
    character(), NULL, NA_character_, "", "ADNIMERGE", "EX", 1, TRUE,
    list("ADNIMERGE2")
  )
  for (source in invalid_sources) {
    expect_error(check_pacc_data_source(source))
    expect_error(derive_pacc_data(data_source = source))
  }
})

test_that("invalid vignette paths fail before rendering", {
  # The wrapper requires data frames but does not inspect their assessment
  # columns until rendering. Empty synthetic frames suffice to reach the
  # vignette-path validation with an explicit external source.
  input_data <- stats::setNames(
    rep(list(data.frame()), 5L),
    c("ADAS", "MMSE", "NEUROBAT", "REGISTRY", "DXSUM")
  )
  run_with_path <- function(path) {
    derive_pacc_data(
      data_source = "EXTERNAL",
      data_list = input_data,
      data_source_date = "2026-10-01",
      vignette_path = path
    )
  }
  for (path in list(character(), NULL, c("one.Rmd", "two.Rmd"), 42)) {
    expect_error(run_with_path(path))
  }
  expect_error(run_with_path(NA_character_), "Can't find")
  expect_error(run_with_path(tempfile(fileext = ".Rmd")), "Can't find")
})
