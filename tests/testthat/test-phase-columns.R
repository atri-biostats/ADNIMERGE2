# Synthetic tests: no ADNI participant data are required.

test_that("remote phase columns are standardized without RID", {
  for (phase_name in c("RMT_Phase", "RMT_PHASE")) {
    dd <- tibble::tibble(KEY = c("a", "b"), VALUE = c(12, 34))
    dd[[phase_name]] <- c("ADNI4", "ADNI4")
    result <- create_col_protocol(dd)
    expect_identical(result$COLPROT, c("ADNI4", "ADNI4"))
    expect_false(phase_name %in% names(result))
    expect_identical(result$KEY, dd$KEY)
    expect_identical(result$VALUE, dd$VALUE)
    expect_equal(nrow(result), nrow(dd))
    expect_false("ORIGPROT" %in% names(result))
  }
})

test_that("agreeing phase columns yield exactly one canonical column", {
  dd <- tibble::tibble(
    KEY = c("a", "b"),
    COLPROT = c("ADNI1", "ADNI4"),
    PHASE = factor(c("ADNI1", "ADNI4")),
    RMT_PHASE = c("ADNI1", "ADNI4"),
    VALUE = c(12, 34)
  )
  result <- create_col_protocol(dd)
  expect_named(result, c("COLPROT", "KEY", "VALUE"))
  expect_identical(result$COLPROT, dd$COLPROT)
  expect_identical(result$VALUE, dd$VALUE)
  expect_identical(create_col_protocol(result), result)
  # The package preparation script passes a list that excludes COLPROT.
  expect_identical(
    create_col_protocol(dd, phaseVar = list_phase_cols(FALSE)), result
  )
})

test_that("agreeing aliases also work without an existing COLPROT", {
  dd <- tibble::tibble(Phase = "ADNI4", RMT_PHASE = "ADNI4", KEY = "a")
  result <- create_col_protocol(dd)
  expect_named(result, c("COLPROT", "KEY"))
  expect_identical(result$COLPROT, "ADNI4")
})

test_that("conflicting values and missingness require explicit review", {
  dd <- tibble::tibble(COLPROT = c("ADNI1", "ADNI4"), RMT_PHASE = c("ADNI1", "ADNI3"))
  expect_error(create_col_protocol(dd), "Conflicting phase columns")
  expect_error(convert_to_missing_value(dd), "Conflicting phase columns")
  for (missing_col in c("COLPROT", "RMT_PHASE")) {
    dd <- tibble::tibble(COLPROT = "ADNI4", RMT_PHASE = "ADNI4")
    dd[[missing_col]] <- NA_character_
    expect_error(create_col_protocol(dd, .strict_check = FALSE), "Conflicting phase columns")
  }
})

test_that("matching missingness retains existing strict and relaxed behavior", {
  dd <- tibble::tibble(COLPROT = c("ADNI4", NA_character_), RMT_PHASE = c("ADNI4", NA_character_))
  expect_error(create_col_protocol(dd, .strict_check = TRUE))
  result <- create_col_protocol(dd, .strict_check = FALSE)
  expect_identical(result$COLPROT, dd$COLPROT)
  expect_false("RMT_PHASE" %in% names(result))
  expect_error(create_col_protocol(tibble::tibble(RMT_PHASE = "UNKNOWN"), .strict_check = FALSE))
})

test_that("single legacy columns and absent phase columns retain their behavior", {
  for (phase_name in c("Phase", "PHASE", "ProtocolID", "COLPROT")) {
    dd <- tibble::tibble(KEY = c("a", "b"), VALUE = c(12, 34))
    dd[[phase_name]] <- c("ADNI1", "ADNI4")
    result <- create_col_protocol(dd)
    expected <- tibble::tibble(COLPROT = c("ADNI1", "ADNI4"), KEY = dd$KEY, VALUE = dd$VALUE)
    expect_identical(result, expected)
  }
  dd <- tibble::tibble(KEY = "a", VALUE = 12)
  expect_identical(create_col_protocol(dd), dd)
  expect_identical(resolve_phase_column(dd), NA_character_)
  empty <- tibble::tibble(COLPROT = character(), RMT_PHASE = character())
  expect_equal(nrow(create_col_protocol(empty)), 0L)
})

test_that("missing-value conversion retains phase-specific rules and row order", {
  dd <- tibble::tibble(
    COLPROT = c("ADNI1", "ADNI4", "ADNI4"),
    RMT_PHASE = c("ADNI1", "ADNI4", "ADNI4"),
    KEY = c("a", "b", "c"), VALUE = c(-1, -1, -4)
  )
  result <- convert_to_missing_value(dd, col_name = "VALUE", value = "-1", phase = "ADNI1")
  expect_identical(result$VALUE, c(NA_real_, -1, -4))
  result <- convert_to_missing_value(result, col_name = "VALUE", value = "-4")
  expect_identical(result$VALUE, c(NA_real_, -1, NA_real_))
  expect_identical(result$KEY, dd$KEY)
  expect_identical(result$COLPROT, dd$COLPROT)
  expect_identical(result$RMT_PHASE, dd$RMT_PHASE)
})

test_that("remote decoding preserves keys and values after standardization", {
  dd <- tibble::tibble(KEY = c("a", "b"), RMT_Phase = c("ADNI4", "ADNI4"), RESULT = c("0", "1"))
  dd <- create_col_protocol(dd)
  result <- replace_values_dataset(
    dd, phaseVar = resolve_phase_column(dd),
    input_values = list(RESULT = list(ADNI4 = list(code = c("0", "1"), decode = c("No", "Yes"))))
  )
  expect_identical(result$KEY, dd$KEY)
  expect_identical(result$RESULT, c("No", "Yes"))
  expect_equal(nrow(result), nrow(dd))
  expect_identical(as.character(result$COLPROT), dd$COLPROT)
})

test_that("dataset categorization accepts agreeing aliases without rename collisions", {
  # tools/ is present in a source checkout but excluded from the built package.
  helper_path <- testthat::test_path("..", "..", "tools", "data-prepare-utils.R")
  skip_if_not(file.exists(helper_path), "Requires the source checkout's tools directory")
  helper_env <- new.env(parent = environment())
  sys.source(helper_path, envir = helper_env)
  dd <- tibble::tibble(COLPROT = c("ADNI1", "ADNI4"), PHASE = c("ADNI1", "ADNI4"))
  result <- helper_env$get_study_phase_category(dd)
  expect_identical(result, tibble::tibble(PHASE = c("adni1", "adni4")))
  dd$PHASE[2] <- "ADNI3"
  expect_error(helper_env$get_study_phase_category(dd), "Conflicting phase columns")
  expect_identical(
    helper_env$get_study_phase_category(tibble::tibble(KEY = "a")),
    tibble::tibble(PHASE = "undefined_phase")
  )
})
