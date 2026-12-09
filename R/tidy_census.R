#' Tidy one census output area CSV into long format
#'
#' The NRS output area files are wide, with 3 lines of title text at the top,
#' a column header that can span up to 5 rows, and a few lines of notes at
#' the bottom. `tidy_census()` reads the file once, pulls out the header rows
#' (the rows with an empty first cell), joins them into column names, keeps
#' only the rows that start with an output area code, and melts those into
#' one row per output area per variable.
#'
#' Keeping only output area rows matters because some files (UV210b, UV601
#' and UV602, for example) pad their title and note lines with commas to the
#' full width of the table, so they can't be skipped by line shape alone.
#'
#' Two quirks in the published files are handled here:
#'
#' * a header cell reading `Mar-15` is the age band `3 - 15` after Excel
#'   turned it into a date (UV210b), so it's put back to `3 - 15`
#' * a table with fewer output areas than a complete table (46,363) gives a
#'   warning. UV608, for example, contains a single output area as
#'   published. The data is still returned. The expected count can be
#'   changed with `options(tidyscotcensus.expected_oas = ...)`.
#'
#' Most of the time you won't call this directly: [census_table()] finds a
#' table by its code and tidies it for you. Use `tidy_census()` on an NRS
#' output area CSV you already have.
#'
#' The dataset code (e.g. `UV601`) comes from the file name, so keep the NRS
#' file names, or at least the `CODE - title.csv` pattern.
#'
#' @param file Path to one output area CSV file.
#' @param collapse_sym Separator used when joining multi-row headers into one
#'   column name.
#' @return A data.table with columns `OA2022`, `Code`, `variable`, `value`
#'   (character, as published) and `value_num` (numeric; `"-"` becomes `NA`).
#' @export
#' @examples
#' \dontrun{
#' tidy_census("UV601 - Economic activity.csv")
#' }
tidy_census <- function(file, collapse_sym = " ") {
  checkmate::assert_file_exists(file, access = "r")
  checkmate::assert_string(collapse_sym)

  code_value <- census_code(file)

  # skip = 0 and header = FALSE: fread finds the first block of rows with a
  # consistent number of columns, and keeps the multi-row header in the data
  # so it can be pulled out below. colClasses = "character" so every value
  # column has the same type before melting.
  int_dt <- quiet_fread(file)
  first_col <- int_dt[["V1"]]

  # header rows have an empty first cell. %chin% returns FALSE for NA.
  headers <- int_dt[first_col %chin% ""]

  # keep only output area rows. This drops title and note lines, including
  # the ones some files pad with commas to the full width of the table.
  int_dt <- int_dt[grepl(oa_pattern, first_col)]
  rm(first_col)

  # "Mar-15" in a header is the age band "3 - 15" after Excel turned it into
  # a date before publication (UV210b). Fix it cell by cell, before the
  # header rows are joined.
  for (j in seq_along(headers)) {
    set(headers, i = which(headers[[j]] %chin% "Mar-15"), j = j,
        value = "3 - 15")
  }

  new_colnames <- vapply(headers, paste, character(1), collapse = collapse_sym,
                         USE.NAMES = FALSE)
  # strip runs of 2 or more underscores here, on a few dozen names, rather
  # than after the melt, where it would run on every row of the long table
  new_colnames <- trimws(gsub("_{2,}", "", new_colnames))
  new_colnames[1L] <- "OA2022"
  rm(headers)

  setnames(int_dt, new_colnames)

  n_oa <- uniqueN(int_dt[["OA2022"]])
  expected <- getOption("tidyscotcensus.expected_oas", 46363L)
  if (n_oa < expected) {
    warning(
      code_value, " has ", format(n_oa, big.mark = ","),
      " output area(s); a complete table has ",
      format(expected, big.mark = ","),
      ". The file looks incomplete as published by NRS.",
      call. = FALSE
    )
  }

  int_dt[, let(Code = code_value)]

  int_dt <- melt(int_dt, id.vars = c("OA2022", "Code"),
                 variable.factor = FALSE)

  # "-" marks a suppressed or nil cell; it becomes NA in value_num
  int_dt[, let(value_num = as.numeric(
    fifelse(grepl("-", value, fixed = TRUE), NA_character_, value)
  ))]

  int_dt[]
}

# 2022 output area codes: S00 followed by 6 digits
oa_pattern <- "^S00[0-9]{6}$"

# fread warns when it hits the notes at the bottom of each file. That's
# expected, so muffle those warnings and let anything else through.
quiet_fread <- function(file) {
  withCallingHandlers(
    fread(file, skip = 0, header = FALSE, colClasses = "character"),
    warning = function(w) {
      if (grepl("Stopped early|Discarded single-line footer",
                conditionMessage(w))) {
        invokeRestart("muffleWarning")
      }
    }
  )
}
