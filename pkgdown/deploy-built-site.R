# Publish already-built files. Do not call pkgdown::deploy_to_branch(): it
# rebuilds in a separate destination and omits our postprocessed indexes.
validate_built_site <- function(site_dir) {
  required <- c(
    "index.html", "reference/index-datasets.html", "reference/index-functions.html",
    "articles/INDEX-LAYOUT.html", "articles/ADNIMERGE2-Data-List.html"
  )
  missing <- required[!file.exists(file.path(site_dir, required))]
  if (length(missing)) {
    stop("Built website is missing required navbar targets: ", paste(missing, collapse = ", "))
  }
  invisible(TRUE)
}

# All Git mutations below are confined to a temporary detached worktree.
# The existing remote branch is required; pushes are ordinary fast-forwards.
deploy_built_site <- function(site_dir, pkg_dir = ".", branch = "gh-pages", remote = "origin") {
  validate_built_site(site_dir)
  site_dir <- normalizePath(site_dir, mustWork = TRUE)
  pkg_dir <- normalizePath(pkg_dir, mustWork = TRUE)
  for (x in list(branch, remote)) {
    if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x) || startsWith(x, "-")) {
      stop("Branch and remote must be nonempty strings without a leading '-'")
    }
  }
  run_git <- function(args, repo = pkg_dir, allowed = 0L) {
    args <- vapply(c("-C", repo, args), shQuote, character(1))
    output <- suppressWarnings(system2("git", args, stdout = TRUE, stderr = TRUE))
    status <- attr(output, "status")
    if (is.null(status)) status <- 0L
    if (!status %in% allowed) stop("Git command failed: ", paste(output, collapse = "\n"))
    list(output = output, status = status)
  }
  run_git(c("check-ref-format", "--branch", branch))
  # A missing publishing branch produces an error without changing the checkout.
  run_git(c("fetch", remote, paste0("refs/heads/", branch)))
  worktree <- tempfile("adnimerge2-site-")
  run_git(c("worktree", "add", "--detach", worktree, "FETCH_HEAD"))
  on.exit(try(run_git(c("worktree", "remove", "--force", worktree)), silent = TRUE), add = TRUE)
  cname_path <- file.path(worktree, "CNAME")
  cname <- if (file.exists(cname_path)) readLines(cname_path, warn = FALSE) else NULL
  old_files <- list.files(worktree, all.files = TRUE, no.. = TRUE, full.names = TRUE)
  old_files <- old_files[basename(old_files) != ".git"]
  if (length(old_files)) unlink(old_files, recursive = TRUE)
  built_files <- list.files(site_dir, all.files = TRUE, no.. = TRUE, full.names = TRUE)
  built_files <- built_files[basename(built_files) != ".git"]
  copied <- file.copy(built_files, worktree, recursive = TRUE, overwrite = TRUE)
  if (!all(copied)) stop("Could not copy all built website files")
  if (!file.exists(cname_path) && !is.null(cname)) writeLines(cname, cname_path)
  if (branch == "gh-pages" && !file.exists(file.path(worktree, ".nojekyll"))) {
    if (!file.create(file.path(worktree, ".nojekyll"))) stop("Could not create .nojekyll")
  }
  validate_built_site(worktree)
  run_git(c("add", "-A"), repo = worktree)
  changed <- run_git(c("diff", "--cached", "--quiet"), repo = worktree, allowed = c(0L, 1L))
  if (changed$status == 0L) return(invisible(FALSE))
  run_git(c("commit", "-m", "Publish completed ADNIMERGE2 website"), repo = worktree)
  run_git(c("push", remote, paste0("HEAD:refs/heads/", branch)), repo = worktree)
  invisible(TRUE)
}
