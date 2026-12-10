#' Find or clear the download and export folder
#'
#' Downloads and exports default to the user cache directory from
#' [tools::R_user_dir()]. Set a different location using
#' `options(tidyscotcensus.cache_dir = "some/path")`.
#'
#' @return `census_cache_dir()` returns the path. `census_cache_clear()`
#'   returns `TRUE` invisibly if the cache was deleted, `FALSE` otherwise.
#' @export
#' @examples
#' census_cache_dir()
census_cache_dir <- function() {
  getOption(
    "tidyscotcensus.cache_dir",
    tools::R_user_dir("tidyscotcensus", which = "cache")
  )
}

#' @rdname census_cache_dir
#' @param ask Ask before deleting? Defaults to `TRUE` in interactive sessions.
#' @export
census_cache_clear <- function(ask = interactive()) {
  checkmate::assert_flag(ask)
  dir <- census_cache_dir()
  if (!dir.exists(dir)) {
    return(invisible(FALSE))
  }
  if (ask) {
    ok <- utils::askYesNo(sprintf("Delete everything in %s?", dir))
    if (!isTRUE(ok)) {
      return(invisible(FALSE))
    }
  }
  unlink(dir, recursive = TRUE)
  invisible(TRUE)
}
