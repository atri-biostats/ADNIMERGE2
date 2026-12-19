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
  expect_identical(rvest::html_text(rvest::html_element(datasets, "h1")), "Datasets")
  expect_identical(rvest::html_text(rvest::html_element(datasets, "title")), "Datasets - fixture")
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
    tree <- function() git(c("ls-tree", "-r", "--name-only", "gh-pages"), wd = remote)
    expect_true(".nojekyll" %in% tree())

    # An existing CNAME is kept; stale files from the previous site are removed.
    seed <- file.path(root, "seed clone")
    git(c("clone", "--branch", "gh-pages", remote, seed), wd = root)
    git(c("config", "user.name", "Website Test"), wd = seed)
    git(c("config", "user.email", "test@example.org"), wd = seed)
    writeLines("docs.example.org", file.path(seed, "CNAME"))
    writeLines("stale", file.path(seed, "stale.html"))
    git(c("add", "."), wd = seed)
    git(c("commit", "-m", "Add CNAME and stale page"), wd = seed)
    git(c("push", "origin", "HEAD:refs/heads/gh-pages"), wd = seed)
    writeLines("COMPLETED index.html v2", file.path(site, "index.html"))
    expect_true(env$deploy_built_site(site, pkg_dir = repo))
    expect_true("CNAME" %in% tree())
    expect_false("stale.html" %in% tree())
    expect_identical(git(c("show", "gh-pages:CNAME"), wd = remote), "docs.example.org")

    # A rejected push fails, leaves the remote unchanged and removes the worktree.
    worktrees <- git(c("worktree", "list"))
    remote_head <- git(c("rev-parse", "gh-pages"), wd = remote)
    hook <- file.path(remote, "hooks", "pre-receive")
    writeLines(c("#!/bin/sh", "exit 1"), hook)
    Sys.chmod(hook, "755")
    writeLines("COMPLETED index.html v3", file.path(site, "index.html"))
    expect_error(env$deploy_built_site(site, pkg_dir = repo), "Git command failed")
    unlink(hook)
    expect_identical(git(c("rev-parse", "gh-pages"), wd = remote), remote_head)
    expect_identical(git(c("worktree", "list")), worktrees)
    expect_identical(git(c("symbolic-ref", "--short", "HEAD")), "main")
    expect_identical(git(c("status", "--porcelain")), before)

    # A missing publishing branch is an error, not a new branch.
    expect_error(env$deploy_built_site(site, pkg_dir = repo, branch = "no-such-branch"), "Git command failed")
    expect_false("no-such-branch" %in% sub("^.*refs/heads/", "", git(c("show-ref"), wd = remote)))

    unlink(file.path(site, "reference", "index-functions.html"))
    expect_error(env$validate_built_site(site), "missing required navbar targets")
    expect_error(env$deploy_built_site(site, pkg_dir = repo), "missing required navbar targets")
  }
  run_test()
})

test_that("the tracked extra.js matches its hold_extra.js source", {
  dir <- testthat::test_path("..", "..", "pkgdown")
  skip_if_not(dir.exists(dir), "Requires the source checkout's pkgdown directory")
  extra <- readLines(file.path(dir, "extra.js"), warn = FALSE)
  # The site build prepends one generated keyword line; nothing else may differ.
  if (length(extra) && startsWith(extra[[1L]], "window.OBJ_KEYWORDS = ")) extra <- extra[-1L]
  expect_identical(extra, readLines(file.path(dir, "hold_extra.js"), warn = FALSE))
})
