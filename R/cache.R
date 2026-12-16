#' Find or clear saved downloads
#'
#' `census_cache_dir()` returns the folder where tidyscotcensus saves the
#' files it downloads from NRS. [census_export()] saves there too, unless you
#' choose another folder. `census_cache_clear()` deletes that folder and
#' everything in it.
#'
#' Clear it to free up space, or to start again after NRS republishes its
#' files. The next call to [census_tables()], [census_table()] or
#' [census_lookup()] downloads the files again. Clearing it also deletes any
#' exports saved in the default folder.
#'
#' By default the folder is in your user cache directory, from
#' [tools::R_user_dir()]. To use a different folder, e.g. on a shared drive,
#' run `options(tidyscotcensus.cache_dir = "path/to/folder")` before you
#' download anything. Add that line to your `.Rprofile` to use it every
#' session.
#'
#' @return `census_cache_dir()` returns the folder path.
#'   `census_cache_clear()` returns `TRUE`, invisibly, if the folder was
#'   deleted, and `FALSE` if there was nothing to delete or you said no.
#' @export
#' @examples
#' census_cache_dir()
#'
#' \dontrun{
#' # see what's saved
#' list.files(census_cache_dir(), recursive = TRUE)
#'
#' # delete it all
#' census_cache_clear()
#' }
census_cache_dir <- function() {
  getOption(
    "tidyscotcensus.cache_dir",
    tools::R_user_dir("tidyscotcensus", which = "cache")
  )
}

#' @rdname census_cache_dir
#' @param ask Set to `FALSE` to delete without asking first. In an
#'   interactive session you're asked by default.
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
