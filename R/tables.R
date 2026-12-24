#' List the census tables
#'
#' Shows the 71 Scotland's Census 2022 tables available at output area
#' level, with their codes and titles. Use it to find the code for the table
#' you want, then pass that code to [census_table()].
#'
#' The first time you run it, it downloads the tables from NRS as one zip
#' file and saves them on your computer. After that it uses the saved copy,
#' so it's quick. [census_cache_dir()] shows where they're saved.
#'
#' @section If the download fails:
#' NRS changes its download links when it republishes files. If the download
#' fails, find the new link for the output area zip on the Scotland's Census
#' website, then run `options(tidyscotcensus.topic_url = "the new link")`
#' and try again.
#'
#' @param refresh Set to `TRUE` to download the tables again, even if you
#'   already have a saved copy.
#' @param quiet Set to `TRUE` to hide the download progress bar.
#' @return A data.table with one row per table:
#'   * `code`: the table code, e.g. `UV601`. Pass this to [census_table()].
#'   * `title`: the table title, as NRS publishes it.
#'   * `file`: where the table's CSV is saved on your computer.
#' @seealso [census_table()] to retrieve a table.
#' @export
#' @examples
#' \dontrun{
#' tabs <- census_tables()
#'
#' # find tables with a word in the title
#' tabs[grepl("health", title, ignore.case = TRUE)]
#'
#' # the same with dplyr
#' library(dplyr)
#' tabs |> filter(grepl("health", title, ignore.case = TRUE))
#' }
census_tables <- function(refresh = FALSE, quiet = FALSE) {
  checkmate::assert_flag(refresh)
  checkmate::assert_flag(quiet)
  files <- download_topic(refresh = refresh, quiet = quiet)
  tables_from_files(files)
}

#' Retrieve a census table
#'
#' Returns one census table by its code, in long format: one row for each
#' output area and each column of the published table. This is the function
#' you'll use most. Find the code with [census_tables()].
#'
#' Every row comes with its total, so you can work out a percentage in one
#' step, with no join. See the examples.
#'
#' @section Columns:
#' * `OA2022`: the 2022 output area code. Use it to add council, HSCP and
#'   other areas with [census_add_geography()].
#' * `Code`: the table code, e.g. `UV302`.
#' * `variable`: the published column heading. NRS splits headings over up
#'   to five rows, and these are joined into one name.
#' * `header_1` to `header_5`: the same heading rows kept separate, top row
#'   first. Rows a table doesn't use are `NA`.
#' * `category`: the category for the row. If the heading has more than one
#'   row, it comes from the first row that changes from column to column and
#'   isn't age bands.
#' * `is_total`: `TRUE` on the total rows, e.g. "All people". Filter these
#'   out before working out percentages. In data.table, use
#'   `dt[!(is_total)]` or `dt[is_total == FALSE]`: `dt[!is_total]` doesn't
#'   work, because data.table reads it as a join, not a filter.
#' * `value`: the value as published, as text.
#' * `value_num`: the value as a number. NRS uses `-` for nil or suppressed
#'   cells, and those are `NA` here.
#' * `total`: the total for the same output area. In a table that's also
#'   broken down by age, like UV210b, it's the total for the same age band,
#'   not the whole output area. On total rows, `total` and `value_num` are
#'   the same.
#'
#' @section Before you rely on the totals:
#' The category row is picked automatically, so check `category` and `total`
#' on a table you haven't used before.
#'
#' NRS added a small amount of noise to the census counts to protect
#' privacy (cell key perturbation). A category can come out a few above its
#' total, by up to 7, so a percentage can go slightly over 100.
#'
#' @section Notes on particular tables:
#' * UV608 has a single output area as published, so it gives a warning.
#'   The data is still returned.
#' * In UV210b, the age band "3 - 15" appears as `Mar-15` in the CSV. It's
#'   changed back to "3 - 15".
#' * UV211b's code is `Uv211b`, with a lower-case "v", as published.
#'   `census_table("UV211b")` still finds it.
#'
#' @param code A table code from [census_tables()], e.g. `"UV302"`. Upper or
#'   lower case both work.
#' @param collapse_sym The separator used when joining the heading rows into
#'   `variable`. A space by default.
#' @return A data.table with the columns listed above.
#' @seealso [census_add_geography()] to add council, HSCP and other areas.
#' @export
#' @examples
#' \dontrun{
#' dt <- census_table("UV302")
#'
#' # percentage in each category, leaving out the total rows
#' dt[is_total == FALSE, pct := 100 * value_num / total]
#' # note: dt[!is_total] doesn't work in data.table; use dt[!(is_total)]
#'
#' # the same with dplyr
#' library(dplyr)
#' census_table("UV302") |>
#'   filter(!is_total) |>
#'   mutate(pct = 100 * value_num / total)
#'
#' # a table also broken down by age: each age band has its own total
#' eng <- census_table("UV210b")
#' eng[is_total == FALSE, pct := 100 * value_num / total]
#' eng[OA2022 == "S00135307", .(category, header_2, value_num, total, pct)]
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
        "The file may have a new link on the NRS website. Find it and set the ",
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
