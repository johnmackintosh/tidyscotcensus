#' List the census output area tables
#'
#' Returns the 71 Scotland's Census 2022 topic tables published at output
#' area level, with their codes and titles. The first call downloads the NRS
#' zip and unzips it into [census_cache_dir()]; later calls use the cached
#' copy.
#'
#' If NRS moves the zip, set `options(tidyscotcensus.topic_url = "...")` to
#' the new link.
#'
#' @param refresh Download the zip again even if a cached copy exists?
#' @param quiet Suppress the download progress bar?
#' @return A data.table with one row per table: `code` (e.g. `UV601`),
#'   `title`, and `file`, the path to the downloaded CSV.
#' @export
#' @examples
#' \dontrun{
#' tabs <- census_tables()
#' tabs[grepl("Economic", title)]
#' }
census_tables <- function(refresh = FALSE, quiet = FALSE) {
  checkmate::assert_flag(refresh)
  checkmate::assert_flag(quiet)
  files <- download_topic(refresh = refresh, quiet = quiet)
  tables_from_files(files)
}

#' Get one census table in tidy format
#'
#' Finds a table by its code, downloading the NRS zip first if needed, and
#' returns it in long format from [tidy_census()].
#'
#' @param code A table code from [census_tables()], e.g. `"UV601"`. Case
#'   doesn't matter.
#' @param collapse_sym Passed to [tidy_census()].
#' @return A data.table with columns `OA2022`, `Code`, `variable`,
#'   `header_1` to `header_5`, `category`, `is_total`, `value`, `value_num`
#'   and `total`. See [tidy_census()].
#' @export
#' @examples
#' \dontrun{
#' dt <- census_table("UV601")
#' dt
#' }
census_table <- function(code, collapse_sym = " ") {
  checkmate::assert_string(code, min.chars = 1L)
  file <- find_table_files(census_tables(), code)
  tidy_census(file, collapse_sym = collapse_sym)
}

# Internal helpers ------------------------------------------------------------

# NRS media URLs contain a hash and change when files are republished.
# Each one can be overridden with an option, so if a file moves, it doesn't mean a
# new package release is required.
census_urls <- function() {
  list(
    topic = getOption(
      "tidyscotcensus.topic_url",
      "https://www.scotlandscensus.gov.uk/media/zz85kfinmf97whklasd98gfkadft5hj4f_Topic2H_20241120_1747/Census-2022-Output-Area-v1.zip"
    ),
    index = getOption(
      "tidyscotcensus.index_url",
      "https://www.nrscotland.gov.uk/media/utrbt5ze/census_2022_index.zip"
    ),
    dz_iz = getOption(
      "tidyscotcensus.dz_iz_url",
      "https://www.nrscotland.gov.uk/media/iz3evrqt/oa22_dz22_iz22.zip"
    )
  )
}

# Download and unzip the topic tables (once), return the CSV paths
download_topic <- function(refresh = FALSE, quiet = FALSE) {
  exdir <- fetch_zip(census_urls()$topic,
                     file.path(census_cache_dir(), "topic"),
                     refresh = refresh, quiet = quiet)
  list_csvs(exdir)
}

# Match table codes (any case) to file paths, with a useful error
find_table_files <- function(tabs, codes) {
  idx <- match(tolower(codes), tolower(tabs[["code"]]))
  if (anyNA(idx)) {
    stop("Unknown table code(s): ", paste(codes[is.na(idx)], collapse = ", "),
         ". Use census_tables() to see the codes.", call. = FALSE)
  }
  tabs[["file"]][idx]
}

tables_from_files <- function(files) {
  data.table(
    code = vapply(files, census_code, character(1), USE.NAMES = FALSE),
    title = census_title(files),
    file = files
  )
}

# used by the tests, which work on a folder of fixture files
list_tables_in <- function(dir) {
  tables_from_files(list_csvs(dir))
}

# Download a zip (once) and unzip it (once). Returns the unzip folder.
fetch_zip <- function(url, dest_dir, refresh = FALSE, quiet = FALSE) {
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  zipfile <- file.path(dest_dir, basename(url))
  exdir <- file.path(dest_dir, tools::file_path_sans_ext(basename(url)))

  if (refresh || !file.exists(zipfile)) {
    # the census zips are big; the default 60 second timeout isn't enough
    op <- options(timeout = max(1800, getOption("timeout")))
    on.exit(options(op), add = TRUE)

    part <- paste0(zipfile, ".part")
    res <- tryCatch(
      utils::download.file(url, part, mode = "wb", quiet = quiet),
      error = function(e) e
    )
    if (inherits(res, "error") || !identical(as.integer(res), 0L)) {
      unlink(part)
      stop(
        "Download failed: ", url, "\n",
        "NRS may have moved the file. Find the new link and set the ",
        "matching tidyscotcensus.*_url option (see ?census_tables and ",
        "?census_lookup).",
        call. = FALSE
      )
    }
    file.rename(part, zipfile)
    unlink(exdir, recursive = TRUE)
  }

  if (!dir.exists(exdir)) {
    utils::unzip(zipfile, exdir = exdir)
  }
  exdir
}

list_csvs <- function(dir) {
  files <- list.files(dir, pattern = "\\.csv$", recursive = TRUE,
                      full.names = TRUE, ignore.case = TRUE)
  if (length(files) == 0L) {
    stop("No CSV files found in ", dir, call. = FALSE)
  }
  sort(files)
}

# "UV601 - Economic activity.csv" -> "UV601"
census_code <- function(file) {
  nm <- basename(file)
  pos <- regexpr(" - ", nm, fixed = TRUE)
  if (pos > 0L) {
    return(trimws(substr(nm, 1L, pos - 1L)))
  }
  # fall back to everything before the first space, underscore or hyphen
  sub("[ _-].*$", "", tools::file_path_sans_ext(nm))
}

census_title <- function(files) {
  nm <- tools::file_path_sans_ext(basename(files))
  has_sep <- grepl(" - ", nm, fixed = TRUE)
  out <- nm
  out[has_sep] <- trimws(sub("^[^-]*? - ", "", nm[has_sep], perl = TRUE))
  out
}
