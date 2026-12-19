# These fixtures contain synthetic values and are installed only in temp libs.
install_website_fixture <- function(lib, version, data_name = NULL, keyword = "fixture") {
  dir.create(lib, recursive = TRUE)
  pkg <- tempfile("adniwebfixture-")
  dir.create(pkg)
  on.exit(unlink(pkg, recursive = TRUE), add = TRUE)
  writeLines(c(
    "Package: adniwebfixture", paste0("Version: ", version),
    "Title: Synthetic Dataset Listing Fixture",
    "Description: Synthetic package for website regression tests.",
    "Author: Test Author", "Maintainer: Test Author <test@example.org>",
    "License: MIT", "Encoding: UTF-8"
  ), file.path(pkg, "DESCRIPTION"))
  writeLines(character(), file.path(pkg, "NAMESPACE"))
  dir.create(file.path(pkg, "man"))
  topic <- if (is.null(data_name)) "fixture" else data_name
  writeLines(c(
    paste0("\\name{", topic, "}"), paste0("\\alias{", topic, "}"),
    if (!is.null(data_name)) "\\docType{data}",
    paste0("\\title{Fixture version ", version, "}"),
    "\\description{Synthetic fixture.}", paste0("\\keyword{", keyword, "}")
  ), file.path(pkg, "man", paste0(topic, ".Rd")))
  if (!is.null(data_name)) {
    dir.create(file.path(pkg, "data"))
    env <- new.env(parent = emptyenv())
    assign(data_name, data.frame(value = 1), envir = env)
    save(list = data_name, envir = env, file = file.path(pkg, "data", paste0(data_name, ".rda")))
  }
  args <- c("CMD", "INSTALL", "--no-byte-compile", "--no-test-load", paste0("--library=", lib), pkg)
  output <- suppressWarnings(system2(file.path(R.home("bin"), "R"), vapply(args, shQuote, character(1)), stdout = TRUE, stderr = TRUE))
  status <- attr(output, "status")
  if (!is.null(status) && status != 0L) stop(paste(output, collapse = "\n"))
  invisible(lib)
}

test_that("dataset lists handle empty packages and honor explicit libraries", {
  run_test <- function() {
    root <- tempfile("adni website fixtures ")
    dir.create(root)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    old_libs <- .libPaths()
    on.exit(.libPaths(old_libs), add = TRUE)
    lib1 <- file.path(root, "lib one")
    lib2 <- file.path(root, "lib two")
    lib0 <- file.path(root, "lib empty")
    install_website_fixture(lib1, "1.0.0", "first_data", "first_keyword")
    install_website_fixture(lib2, "2.0.0", "second_data", "second_keyword")
    install_website_fixture(lib0, "3.0.0")
    .libPaths(c(lib1, old_libs))
    expect_identical(list_pkg_data("adniwebfixture")$data_name, "first_data")
    expect_identical(list_pkg_data("adniwebfixture", lib.loc = lib2)$data_name, "second_data")
    expect_identical(
      list_pkg_data("adniwebfixture", lib.loc = lib0),
      tibble::tibble(package = character(), data_name = character(), data_label = character())
    )
    keywords <- list_pkg_object_by_keyword("adniwebfixture", lib.loc = lib2)
    expect_true("second_keyword" %in% keywords$keyword)
    expect_false("first_keyword" %in% keywords$keyword)
    joined <- list_pkg_dataset_by_keyword("adniwebfixture", lib.loc = lib2)
    expect_identical(joined$data_name, "second_data")
    expect_identical(joined$keyword, "second_keyword")
  }
  run_test()
})
