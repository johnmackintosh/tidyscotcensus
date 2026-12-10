if (!requireNamespace("nanoparquet", quietly = TRUE) ||
    !requireNamespace("duckdb", quietly = TRUE) ||
    !requireNamespace("DBI", quietly = TRUE)) {
  exit_file("nanoparquet, duckdb and DBI needed")
}

# census_export() works on table codes from the NRS download. The tests use
# the fixture file instead, through export_files(), which does the work.
export_files <- tidyscotcensus:::export_files

# the fixture has 12 output areas, not the 46,363 in a real table
op <- options(tidyscotcensus.expected_oas = 12L)

td <- file.path(tempdir(), "tsc-export-src")
dir.create(td, showWarnings = FALSE)
f <- file.path(td, "UV999 - Test table.csv")
expect_true(file.copy("UV999-test.csv", f, overwrite = TRUE))

out <- file.path(tempdir(), "tsc-export-out")
unlink(out, recursive = TRUE)

res <- export_files(f, format = c("parquet", "duckdb"), dir = out,
                    progress = FALSE)

# print what export_files() caught, rather than just a row count
export_errors <- paste(res$errors$stage, res$errors$error, sep = ": ",
                       collapse = " | ")
expect_equal(nrow(res$errors), 0L, info = export_errors)
if (nrow(res$errors) > 0L) {
  exit_file(paste("export failed on the fixture:", export_errors))
}
expect_true(file.exists(file.path(out, "parquet", "UV999.parquet")))
expect_true(file.exists(file.path(out, "census.duckdb")))

pq_files <- list.files(res$parquet, recursive = TRUE, full.names = TRUE)
pq <- nanoparquet::read_parquet(pq_files[1])
expect_equal(nrow(pq), 36L)
expect_equal(sort(names(pq)),
             sort(c("OA2022", "Code", "variable",
                    "header_1", "header_2", "header_3", "header_4", "header_5",
                    "category", "is_total", "value", "value_num", "total")))
expect_true(is.logical(pq$is_total))
rm(pq)

count_rows <- function(path) {
  drv <- tidyscotcensus:::duckdb_driver(path)
  con <- DBI::dbConnect(drv)
  on.exit({
    DBI::dbDisconnect(con)
    duckdb::duckdb_shutdown(drv)
  })
  as.integer(DBI::dbGetQuery(con, "SELECT count(*) AS n FROM census_data")$n)
}
expect_equal(count_rows(res$duckdb), 36L)

# exporting the same table again replaces it rather than appending a copy
res <- export_files(f, format = c("parquet", "duckdb"), dir = out,
                    progress = FALSE)
rerun_errors <- paste(res$errors$stage, res$errors$error, sep = ": ",
                      collapse = " | ")
expect_equal(nrow(res$errors), 0L, info = rerun_errors)
expect_equal(count_rows(res$duckdb), 36L)
pq_files <- list.files(res$parquet, recursive = TRUE, full.names = TRUE)
expect_equal(length(pq_files), 1L)

# a bad file is logged and skipped, and the good one still gets written
msg <- NULL
res <- withCallingHandlers(
  export_files(c(f, file.path(td, "missing.csv")), format = "duckdb",
               dir = out, progress = FALSE),
  warning = function(w) {
    msg <<- conditionMessage(w)
    invokeRestart("muffleWarning")
  }
)
expect_true(grepl("1 of 2 files failed", msg))
expect_equal(res$errors$file, "missing.csv")
expect_equal(res$errors$stage, "tidy")
expect_equal(count_rows(res$duckdb), 36L)

# a DuckDB file made by an older version (no header columns) gets a plain
# error, not a confusing one from DBI
old_db <- file.path(tempdir(), "tsc-old.duckdb")
unlink(old_db)
drv <- tidyscotcensus:::duckdb_driver(old_db)
con <- DBI::dbConnect(drv)
DBI::dbWriteTable(con, "census_data",
                  data.frame(OA2022 = "S00135307", Code = "UV999",
                             variable = "Sex Female", value = "6",
                             value_num = 6))
expect_error(tidyscotcensus:::write_duckdb_table(tidy_census(f), con),
             pattern = "Delete the DuckDB file")
DBI::dbDisconnect(con)
duckdb::duckdb_shutdown(drv)
unlink(old_db)

# argument checks
expect_error(export_files(f, format = "csv", dir = out))
expect_error(census_export(codes = 1))

options(op)
