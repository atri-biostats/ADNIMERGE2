website_helper_env <- function(file) {
  path <- testthat::test_path("..", "..", "pkgdown", file)
  skip_if_not(file.exists(path), "Requires the source checkout's pkgdown directory")
  env <- new.env(parent = environment())
  sys.source(path, envir = env)
  env
}

test_that("split pages update headings and remove other sections", {
  skip_if_not_installed("rvest")
  skip_if_not_installed("xml2")
  skip_if_not_installed("yaml")
  env <- website_helper_env("split-index-utils.R")
  root <- tempfile("split-site-")
  dir.create(root)
  site <- file.path(root, "custom-output")
  dir.create(file.path(site, "reference"), recursive = TRUE)
  writeLines(c(
    "reference:", "  - title: Dataset Section", "  - title: Function Section"
  ), file.path(root, "_pkgdown.yml"))
  index <- file.path(site, "reference", "index.html")
  html <- paste0(
    '<html><head><title>Package index - fixture</title></head><body>',
    '<main id="main"><h1>Package index</h1>',
    '<div class="section level2"><h2 id="data-id">Dataset Section</h2><p>DATA CONTENT</p></div>',
    '<div class="section level2"><h2 id="function-id">Function Section</h2><p>FUNCTION CONTENT</p></div>',
    '</main><nav id="toc"><a href="#data-id">Data</a><a href="#function-id">Functions</a></nav>',
    '</body></html>'
  )
  writeLines(html, index)
  groups <- list(Datasets = "Dataset Section", Functions = "Function Section")
  env$split_reference_index(root, groups, site_dir = site)
  datasets <- xml2::read_html(file.path(site, "reference", "index-datasets.html"))
  expect_identical(rvest::html_text(rvest::html_element(datasets, "h1")), "datasets")
  expect_match(rvest::html_text(datasets), "DATA CONTENT")
  expect_false(grepl("FUNCTION CONTENT", rvest::html_text(datasets), fixed = TRUE))
  expect_identical(rvest::html_attr(rvest::html_elements(datasets, "#toc a"), "href"), "#data-id")
  expect_identical(readLines(index, warn = FALSE), html)
  writeLines(sub("<h1>Package index</h1>", "", html, fixed = TRUE), index)
  expect_error(env$split_reference_index(root, groups, site_dir = site), NA)
  unlink(root, recursive = TRUE)
})

test_that("dataset table options remain flat when callbacks are added", {
  skip_if_not_installed("knitr")
  skip_if_not_installed("DT")
  skip_if_not_installed("htmltools")
  skip_if_not_installed("jsonlite")
  skip_if_not_installed("ADNIMERGE2")
  path <- testthat::test_path("..", "..", "vignettes", "ADNIMERGE2-Data-List.Rmd")
  skip_if_not(file.exists(path), "Requires the source vignette")
  setup <- function() {
    lines <- readLines(path, warn = FALSE)
    start <- grep("^```\\{r setup,", lines)[[1L]]
    end <- which(seq_along(lines) > start & lines == "```")[[1L]]
    old <- knitr::opts_chunk$get()
    on.exit(knitr::opts_chunk$set(old), add = TRUE)
    env <- new.env(parent = environment())
    eval(parse(text = lines[seq.int(start + 1L, end - 1L)]), envir = env)
    env
  }
  env <- setup()
  widget <- env$datatable(data.frame(x = 1:3), paging = FALSE, pageLength = 25,
                          searching = FALSE, count_col = "x", filter = "top")
  expect_identical(widget$x$options$pageLength, 25)
  expect_false(widget$x$options$paging)
  expect_false(widget$x$options$searching)
  expect_true(inherits(widget$x$options$rowCallback, "JS_EVAL"))
  expect_true(inherits(widget$x$options$drawCallback, "JS_EVAL"))
})

test_that("publishing keeps completed split pages and the source checkout", {
  skip_if(!nzchar(Sys.which("git")), "Requires Git")
  env <- website_helper_env("deploy-built-site.R")
  run_test <- function() {
    root <- tempfile("website publish fixture ")
    dir.create(root)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    repo <- file.path(root, "source repo")
    remote <- file.path(root, "remote.git")
    site <- file.path(root, "completed site")
    dir.create(repo)
    dir.create(site)
    git <- function(args, wd = repo) {
      quoted <- vapply(c("-C", wd, args), shQuote, character(1))
      output <- suppressWarnings(system2("git", quoted, stdout = TRUE, stderr = TRUE))
      status <- attr(output, "status")
      if (!is.null(status) && status != 0L) stop(paste(output, collapse = "\n"))
      output
    }
    git("init")
    git(c("symbolic-ref", "HEAD", "refs/heads/main"))
    git(c("config", "user.name", "Website Test"))
    git(c("config", "user.email", "test@example.org"))
    writeLines("source checkout", file.path(repo, "source.txt"))
    git(c("add", "."))
    git(c("commit", "-m", "Initial fixture"))
    git(c("init", "--bare", remote))
    git(c("remote", "add", "origin", remote))
    git(c("push", "origin", "HEAD:refs/heads/gh-pages"))
    writeLines("local change", file.path(repo, "uncommitted.txt"))
    before <- git(c("status", "--porcelain"))
    required <- c("index.html", "reference/index-datasets.html", "reference/index-functions.html",
                  "articles/INDEX-LAYOUT.html", "articles/ADNIMERGE2-Data-List.html")
    for (file in required) {
      dir.create(dirname(file.path(site, file)), recursive = TRUE, showWarnings = FALSE)
      writeLines(paste("COMPLETED", file), file.path(site, file))
    }
    expect_true(env$deploy_built_site(site, pkg_dir = repo))
    expect_identical(git(c("symbolic-ref", "--short", "HEAD")), "main")
    expect_identical(git(c("status", "--porcelain")), before)
    expect_identical(
      git(c("show", "gh-pages:reference/index-datasets.html"), wd = remote),
      "COMPLETED reference/index-datasets.html"
    )
    expect_false(env$deploy_built_site(site, pkg_dir = repo))
    unlink(file.path(site, "reference", "index-functions.html"))
    expect_error(env$validate_built_site(site), "missing required navbar targets")
  }
  run_test()
})
