#' Save census tables to Parquet or DuckDB
#'
#' Saves census tables as Parquet files, a DuckDB database, or both, so you
#' can query them later without reading the CSVs again. Use it when you want
#' several tables, or all 71, in one place.
#'
#' Each table is saved with the same columns as [census_table()]. Tables are
#' done one at a time, so only one is in memory at once. If a table fails,
#' it's skipped and listed in the result, and the rest carry on.
#'
#' @section Where the files go:
#' * Parquet: one file per table in `dir/parquet`, named after the table
#'   code, e.g. `UV302.parquet`.
#' * DuckDB: every table you export goes into a single `census_data` table
#'   in `dir/census.duckdb`. Filter on `Code` to return one table.
#' * With `lookup = TRUE`, the output area lookup from [census_lookup()] is
#'   saved too: `dir/oa_lookup.parquet`, or an `oa_lookup` table in DuckDB.
#'   Join it on `OA2022` to filter by council, HSCP, data zone and so on.
#'
#' @section Notes:
#' * Exporting a table again replaces it, so you can re-run without
#'   creating duplicates.
#' * On Windows, a file that's open somewhere else can't be replaced. Close
#'   any DuckDB connection or program using the output files before
#'   exporting again.
#' * If the DuckDB file was made by an older version of tidyscotcensus with
#'   different columns, the export stops with an error. Delete the file and
#'   export again.
#' * Parquet needs the nanoparquet package. DuckDB needs DBI and duckdb.
#'
#' @param codes Table codes to save, e.g. `c("UV302", "UV402")`. Leave as
#'   `NULL` to save all 71. [census_tables()] lists the codes.
#' @param format `"parquet"`, `"duckdb"`, or both, which is the default.
#' @param dir The folder to save to. By default, an `export` folder inside
#'   [census_cache_dir()].
#' @param lookup Set to `TRUE` to save the output area lookup as well.
#' @param collapse_sym The separator used when joining the heading rows into
#'   `variable`, as in [census_table()].
#' @param progress Set to `FALSE` to hide the progress bar.
#' @return A list, returned invisibly:
#'   * `parquet`: the Parquet folder, or `NULL` if you didn't save Parquet.
#'   * `duckdb`: the DuckDB file, or `NULL` if you didn't save DuckDB.
#'   * `errors`: a data.table of any tables that failed, with the file, the
#'     step that failed (`tidy`, `parquet` or `duckdb`) and the error
#'     message. Empty if everything worked.
#' @seealso [census_table()] for the columns.
#' @export
#' @examples
#' \dontrun{
#' # all 71 tables, as Parquet and DuckDB, with the lookup
#' res <- census_export(lookup = TRUE)
#' res$errors
#'
#' # just two tables, Parquet only
#' res <- census_export(c("UV302", "UV402"), format = "parquet")
#' uv302 <- nanoparquet::read_parquet(file.path(res$parquet, "UV302.parquet"))
#'
#' # query the DuckDB file: percentage in each category of UV302, for each
#' # HSCP in NHS Lothian
#' res <- census_export("UV302", format = "duckdb", lookup = TRUE)
#' con <- DBI::dbConnect(duckdb::duckdb(dbdir = res$duckdb, read_only = TRUE))
#' DBI::dbGetQuery(con, "
#'   SELECT l.IA2019_name, c.category,
#'          sum(c.value_num) AS n,
#'          sum(c.total) AS total,
#'          round(100 * sum(c.value_num) / sum(c.total), 1) AS pct
#'   FROM census_data c
#'   JOIN oa_lookup l USING (OA2022)
#'   WHERE c.Code = 'UV302' AND NOT c.is_total AND l.HBA2019_name = 'Lothian'
#'   GROUP BY ALL
#'   ORDER BY ALL
#' ")
#' DBI::dbDisconnect(con)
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
