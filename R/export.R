#' Export census tables to Parquet or DuckDB
#'
#' Runs [tidy_census()] on each table in turn and writes the result straight
#' to Parquet, DuckDB or both - only one table is in memory at a time. If a
#' table fails, that is logged and the table is skipped; any remaining
#' processing carries on.
#'
#' Parquet output is stored as one file per table, named after its code
#' (`UV601.parquet`), written with nanoparquet. DuckDB output is one
#' `census_data` table in `census.duckdb`, written with DBI and duckdb.
#' Exporting a table again replaces any existing version, so you can re-run
#' without creating duplicates. On Windows, make sure all existing output
#' files are closed before exporting, to avoid locks.
#'
#' With `lookup = TRUE` the output area lookup from [census_lookup()] is
#' written alongside the data (`oa_lookup.parquet`, or an `oa_lookup` table
#' in DuckDB), so you can join to council, HSCP or data zone and filter
#' there.
#'
#' @param codes Table codes to export, e.g. `c("UV601", "UV602")`. `NULL`,
#'   the default, exports all of them. See [census_tables()].
#' @param format `"parquet"`, `"duckdb"`, or both (the default).
#' @param dir Output folder. Parquet goes in `dir/parquet`, one file per
#'   table, and DuckDB in `dir/census.duckdb`.
#' @param lookup Also write the output area lookup?
#' @param collapse_sym Passed to [tidy_census()].
#' @param progress Show a progress bar?
#' @return A list, invisibly: `parquet` and `duckdb` paths (or `NULL`), and
#'   `errors`, a data.table of any files that failed, the stage that
#'   failed (`tidy`, `parquet` or `duckdb`) and the error message.
#' @export
#' @examples
#' \dontrun{
#' # all 71 tables, to Parquet and DuckDB
#' res <- census_export()
#' res$errors
#'
#' # DuckDB only, with the geography lookup
#' res <- census_export(format = "duckdb", lookup = TRUE)
#'
#' # a couple of tables
#' res <- census_export(c("UV601", "UV602"))
#' }
census_export <- function(codes = NULL,
                          format = c("parquet", "duckdb"),
                          dir = file.path(census_cache_dir(), "export"),
                          lookup = FALSE,
                          collapse_sym = " ",
                          progress = interactive()) {
  checkmate::assert_character(codes, min.len = 1L, any.missing = FALSE,
                              null.ok = TRUE)
  checkmate::assert_flag(progress)
  tabs <- census_tables(quiet = !progress)
  files <- if (is.null(codes)) tabs[["file"]] else find_table_files(tabs, codes)
  export_files(files, format = format, dir = dir, lookup = lookup,
               collapse_sym = collapse_sym, progress = progress)
}

# Does the work for census_export(), on file paths rather than codes, so the
# tests can run it on fixture files.
export_files <- function(files,
                         format = c("parquet", "duckdb"),
                         dir = file.path(census_cache_dir(), "export"),
                         lookup = FALSE,
                         collapse_sym = " ",
                         progress = interactive()) {
  checkmate::assert_character(files, min.len = 1L, any.missing = FALSE)
  format <- match.arg(format, c("parquet", "duckdb"), several.ok = TRUE)
  checkmate::assert_string(dir, min.chars = 1L)
  checkmate::assert_flag(lookup)
  checkmate::assert_flag(progress)

  use_pq <- "parquet" %in% format
  use_db <- "duckdb" %in% format
  if (use_pq) need_pkg("nanoparquet")
  if (use_db) {
    need_pkg("DBI")
    need_pkg("duckdb")
  }

  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  pq_dir <- if (use_pq) file.path(dir, "parquet") else NULL
  db_path <- if (use_db) file.path(dir, "census.duckdb") else NULL

  if (use_db) {
    drv <- duckdb_driver(db_path)
    con <- DBI::dbConnect(drv)
    on.exit({
      DBI::dbDisconnect(con)
      duckdb::duckdb_shutdown(drv)
    }, add = TRUE)
  }

  n <- length(files)
  errors <- vector("list", n)
  if (progress) {
    pb <- utils::txtProgressBar(min = 0, max = n, style = 3)
    on.exit(close(pb), add = TRUE)
  }

  for (i in seq_len(n)) {
    stage <- "tidy"
    msg <- tryCatch({
      dt <- tidy_census(files[i], collapse_sym = collapse_sym)
      stage <- "parquet"
      if (use_pq) write_parquet_tables(dt, pq_dir)
      stage <- "duckdb"
      if (use_db) write_duckdb_table(dt, con)
      NULL
    }, error = function(e) conditionMessage(e))

    if (!is.null(msg)) {
      errors[[i]] <- data.table(file = basename(files[i]), stage = stage,
                                error = msg)
    }
    if (progress) utils::setTxtProgressBar(pb, i)
  }

  errors <- rbindlist(errors)
  if (nrow(errors) == 0L) {
    errors <- data.table(file = character(), stage = character(),
                         error = character())
  } else {
    warning(nrow(errors), " of ", n, " files failed. ",
            "See the `errors` element of the result.", call. = FALSE)
  }

  if (lookup) {
    lk <- census_lookup(quiet = !progress)
    if (use_pq) {
      nanoparquet::write_parquet(lk, file.path(dir, "oa_lookup.parquet"))
    }
    if (use_db) DBI::dbWriteTable(con, "oa_lookup", lk, overwrite = TRUE)
  }

  invisible(list(parquet = pq_dir, duckdb = db_path, errors = errors))
}

# Keep DuckDB's extension and secrets store out of the user's home folder
# where the installed duckdb version allows it (the shared_home argument is
# recent, so check for it rather than requiring a minimum version).
duckdb_driver <- function(path) {
  if ("shared_home" %in% names(formals(duckdb::duckdb))) {
    duckdb::duckdb(dbdir = path, shared_home = FALSE)
  } else {
    duckdb::duckdb(dbdir = path)
  }
}
