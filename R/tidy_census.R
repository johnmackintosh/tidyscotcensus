#' Tidy one census output area CSV into long format
#'
#' The NRS output area files are wide, with 3 lines of title text at the top,
#' a column header that can span up to 5 rows, and a few lines of notes at
#' the bottom. `tidy_census()` reads the file once, pulls out the header rows
#' (the rows with an empty first cell), joins them into column names, keeps
#' only the rows that start with an output area code, and melts those into
#' one row per output area per variable.
#'
#' Keeping only the output area rows is important because some files (UV210b, UV601
#' and UV602, for example) pad their title and note lines with commas to the
#' full width of the table, so they can't be skipped by line shape alone.
#'
#' The header rows are also kept apart, in `header_1` (the top row) to
#' `header_5`. Header rows that are blank all the way across are dropped, and
#' levels a table doesn't use are `NA`, so every table has the same columns.
#'
#' Each row also has its total, so you can calculate a percentage without a
#' join.
#'
#' * `category` is the row's category, e.g. "Speaks English well". If a
#'   table has more than one header row, it comes from the first one that
#'   changes from column to column and isn't age bands.
#' * `is_total` is `TRUE` on the total rows, e.g. "All people". Filter these
#'   out before calculating percentages.
#' * `total` is the matching total for that output area. In a table crossed
#'   with age, like UV210b, it's the total for the same age band, not the
#'   whole output area. On total rows, `total` and `value_num` are the same.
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
#' @return A data.table with columns `OA2022`, `Code`, `variable` (the
#'   header rows joined into one name), `header_1` to `header_5` (the header
#'   rows kept apart, top row first), `category`, `is_total`, `value`
#'   (character, as published), `value_num` (numeric; `"-"` becomes `NA`) and
#'   `total`.
#' @export
#' @examples
#' \dontrun{
#' dt <- tidy_census("UV210b - English language skills (6) by age (6).csv")
#'
#' # percentages, leaving out the total rows
#' dt[is_total == FALSE, pct := 100 * value_num / total]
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

  # drop header rows that are blank all the way across (UV210b has one)
  hm <- as.matrix(headers)
  filled <- !is.na(hm) & hm != ""
  headers <- headers[rowSums(filled[, -1L, drop = FALSE]) > 0L]
  rm(hm, filled)

  n_levels <- nrow(headers)
  if (n_levels > max_header_levels) {
    stop(code_value, " has ", n_levels, " header rows; tidyscotcensus ",
         "handles up to ", max_header_levels, ".", call. = FALSE)
  }

  # "Mar-15" in a header is the age band "3 - 15" after Excel turned it into
  # a date before publication (UV210b). Fix it cell by cell, before the
  # header rows are used.
  for (j in seq_along(headers)) {
    set(headers, i = which(headers[[j]] %chin% "Mar-15"), j = j,
        value = "3 - 15")
  }

  # one vector per header row, one value per data column (OA column dropped).
  # Runs of 2 or more underscores are stripped here, on a few dozen labels,
  # rather than after the melt, where it would run on every row.
  levels_by_row <- lapply(seq_len(n_levels), function(r) {
    clean_label(unlist(headers[r], use.names = FALSE))[-1L]
  })

  new_colnames <- vapply(headers, paste, character(1), collapse = collapse_sym,
                         USE.NAMES = FALSE)
  new_colnames <- clean_label(new_colnames)
  new_colnames[1L] <- "OA2022"
  rm(headers)

  setnames(int_dt, new_colnames)
  n_rows <- nrow(int_dt)
  tab_str <- table_structure(levels_by_row, n_cols = ncol(int_dt) - 1L)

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

  # melt stacks the data columns in order, one block of n_rows per column,
  # so each header label repeats n_rows times
  header_cols <- paste0("header_", seq_len(max_header_levels))
  for (k in seq_len(max_header_levels)) {
    vals <- if (k <= n_levels) {
      rep(levels_by_row[[k]], each = n_rows)
    } else {
      NA_character_
    }
    int_dt[, (header_cols[k]) := vals]
  }

  # "-" marks a suppressed or nil cell; it becomes NA in value_num
  int_dt[, let(value_num = as.numeric(
    fifelse(grepl("-", value, fixed = TRUE), NA_character_, value)
  ))]

  # category, total flag and each row's total. Done per data column, then
  # spread over the melted rows: column j is rows (j - 1) * n_rows + 1 to
  # j * n_rows, and its total sits in the same rows of column total_col[j].
  n_cols <- length(tab_str$category)
  total_idx <- rep((tab_str$total_col - 1L) * n_rows, each = n_rows) +
    rep(seq_len(n_rows), times = n_cols)
  int_dt[, ("category") := rep(tab_str$category, each = n_rows)]
  int_dt[, ("is_total") := rep(tab_str$is_total, each = n_rows)]
  int_dt[, ("total") := int_dt[["value_num"]][total_idx]]
  rm(total_idx)

  setcolorder(int_dt, c("OA2022", "Code", "variable", header_cols,
                        "category", "is_total", "value", "value_num",
                        "total"))
  int_dt[]
}

# Work out, for each data column, its category label, whether it's a total
# column, and which column holds its total. `levels_by_row` has one vector
# per header row, one label per data column.
#
# The category row is the first header row that varies and isn't age bands
# (or the first that varies, if they all look like age). Its first label is
# the total. A column's total is the total column with the same labels in
# every other varying header row. If that finds nothing and the table has a
# single total column, that column is used (nested headers, where the other
# rows break a category down rather than cross it with something else).
table_structure <- function(levels_by_row, n_cols) {
  none <- list(category = rep(NA_character_, n_cols),
               is_total = rep(FALSE, n_cols),
               total_col = rep(NA_integer_, n_cols))
  if (n_cols == 0L || length(levels_by_row) == 0L) {
    return(none)
  }

  varying <- which(vapply(levels_by_row, function(x) {
    length(unique(x)) > 1L
  }, logical(1)))
  if (length(varying) == 0L) {
    return(none)
  }

  not_age <- varying[!vapply(levels_by_row[varying], looks_like_age,
                             logical(1))]
  cat_row <- if (length(not_age) > 0L) not_age[1L] else varying[1L]

  category <- levels_by_row[[cat_row]]
  is_total <- category == category[1L]

  # the labels in every other varying row identify a column's "group"
  others <- setdiff(varying, cat_row)
  group_key <- if (length(others) > 0L) {
    do.call(paste, c(levels_by_row[others], sep = "\r"))
  } else {
    rep("", n_cols)
  }

  tot_cols <- which(is_total)
  total_col <- tot_cols[match(group_key, group_key[tot_cols])]
  if (length(tot_cols) == 1L) {
    total_col[is.na(total_col)] <- tot_cols
  }

  list(category = category, is_total = is_total, total_col = total_col)
}

# Mostly age bands ("16 - 24", "16 to 24", "65 and over", "Under 16",
# "Aged 5"), ignoring the first label, which is the total
looks_like_age <- function(x) {
  labs <- unique(x)[-1L]
  age_pattern <- paste0(
    "^(aged )?",
    "([0-9]+ ?(-|to) ?[0-9]+|[0-9]+ (and|or) over|under [0-9]+|[0-9]+)",
    "( years?)?$"
  )
  age <- grepl(age_pattern, labs, ignore.case = TRUE)
  length(labs) > 0L && mean(age) > 0.5
}

# 2022 output area codes: S00 followed by 6 digits
oa_pattern <- "^S00[0-9]{6}$"

# NRS headers span up to 5 rows. Every table gets this many header columns,
# so tables can be stacked or written to one DuckDB table.
max_header_levels <- 5L

clean_label <- function(x) {
  trimws(gsub("_{2,}", "", to_utf8(x)))
}

# Some NRS files are saved as Latin-1 rather than UTF-8, which matters for
# Gaelic place names with accents. R reads the bytes without complaint, but
# they print wrongly and DuckDB refuses them. Convert anything that isn't
# valid UTF-8 from Latin-1, and leave everything else alone.
to_utf8 <- function(x) {
  bad <- !is.na(x) & !validUTF8(x)
  if (any(bad)) {
    x[bad] <- iconv(x[bad], from = "latin1", to = "UTF-8")
  }
  x
}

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
