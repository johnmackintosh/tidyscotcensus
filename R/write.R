# Internal writers used by census_export(). Both replace any existing data
# for the same table code, so each export doesn't create duplicates of existing files.

# One Parquet file per table code, named after the code (UV601.parquet),
# written with nanoparquet.
write_parquet_tables <- function(data, path) {
  check_written_cols(data)
  checkmate::assert_string(path, min.chars = 1L)
  need_pkg("nanoparquet")
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  codes <- data[["Code"]]
  for (code in unique(codes)) {
    dest <- file.path(path, paste0(code, ".parquet"))
    tryCatch(
      nanoparquet::write_parquet(data[codes == code, ], dest),
      error = function(e) {
        stop("Couldn't write ", dest, ": ", conditionMessage(e),
             windows_lock_hint(dest), call. = FALSE)
      }
    )
  }
  invisible(data)
}

# One DuckDB table holding every census table, created on the first call.
# Rows for the same code are deleted before the new ones are appended. If the
# existing table has different columns (made by an older version of the
# package), say so plainly rather than failing inside DBI.
write_duckdb_table <- function(data, con, table = "census_data") {
  check_written_cols(data)
  checkmate::assert_string(table, min.chars = 1L)
  need_pkg("DBI")
  need_pkg("duckdb")

  if (DBI::dbExistsTable(con, table)) {
    existing <- DBI::dbListFields(con, table)
    if (!setequal(existing, names(data))) {
      stop("The ", table, " table in this DuckDB file has different columns ",
           "from the data being written. It was probably made by an older ",
           "version of tidyscotcensus. Delete the DuckDB file and export ",
           "again.", call. = FALSE)
    }
    codes <- paste(DBI::dbQuoteString(con, unique(data[["Code"]])),
                   collapse = ", ")
    DBI::dbExecute(con, paste0(
      "DELETE FROM ", DBI::dbQuoteIdentifier(con, table),
      " WHERE \"Code\" IN (", codes, ")"
    ))
    DBI::dbAppendTable(con, table, data)
  } else {
    DBI::dbWriteTable(con, table, data)
  }
  invisible(data)
}

# On Windows, a file that's open somewhere else can't be overwritten, and
# the error doesn't make this clear. Add a hint when that's the likely cause.
windows_lock_hint <- function(dest) {
  if (.Platform$OS.type != "windows" || !file.exists(dest)) {
    return("")
  }
  paste0(
    "\nThe file may be open somewhere else: another R session, DuckDB, or ",
    "a file viewer. On Windows an open file can't be overwritten. Close it ",
    "and try again."
  )
}

check_written_cols <- function(data) {
  checkmate::assert_data_frame(data, min.rows = 1L)
  checkmate::assert_names(names(data), must.include = c("OA2022", "Code"))
}

need_pkg <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("The ", pkg, " package is needed for this. ",
         "Install it with install.packages(\"", pkg, "\").", call. = FALSE)
  }
}
