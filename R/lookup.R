#' Lookup from 2022 output areas to higher geographies
#'
#' Downloads two NRS files (cached after the first call) and joins them on
#' the output area code:
#'
#' * the 2022 Census Index "Output Area to Higher Area" table, which has the
#'   council area, health board, health and social care partnership, and
#'   other geographies such as settlement, locality and electoral ward
#' * the output area 2022 to data zone 2022 and intermediate zone 2022 lookup
#'
#' Column names are the standard NRS ones (`CA2019`, `HBA2019`, `IA2019`
#' and so on), so they'll match other datasets that use them. Each
#' geography also gets a name column with `_name` on the end, e.g.
#' `CA2019_name` holds "Highland" where `CA2019` holds `S12000017`. Run
#' [census_geographies()] to see what every column is, with a plain label
#' for each (`council_area`, `hscp` and so on).
#'
#' NRS assigns each output area to a higher area by where its centre point
#' falls (best fit). Totals built up from output areas can therefore differ
#' slightly from figures built from postcodes or published for the higher
#' area directly.
#'
#' Codes are kept as text. `SIMD2020`, `Easting`, `Northing`, `Hect` and
#' `SqKM` are numbers. Blank codes, for example `CSETT2022` for an output
#' area outside any settlement, are `NA`.
#'
#' If NRS moves either file, set `tidyscotcensus.index_url` or
#' `tidyscotcensus.dz_iz_url`. If the index zip changes its file names, set
#' `tidyscotcensus.index_pattern` to a regex matching the higher area file.
#'
#' @param refresh Download again even if a cached copy exists?
#' @param quiet Suppress the download progress bar?
#' @return A data.table with one row per 2022 output area, keyed on `OA2022`.
#' @seealso [census_geographies()] for what each column is,
#'   [census_add_geography()] to join it onto census data.
#' @export
#' @examples
#' \dontrun{
#' lookup <- census_lookup()
#' lookup[CA2019_name == "Highland", .N, by = IA2019_name]
#' }
census_lookup <- function(refresh = FALSE, quiet = FALSE) {
  checkmate::assert_flag(refresh)
  checkmate::assert_flag(quiet)

  urls <- census_urls()
  dir <- file.path(census_cache_dir(), "lookup")

  idx_dir <- fetch_zip(urls$index, dir, refresh = refresh, quiet = quiet)
  dz_dir <- fetch_zip(urls$dz_iz, dir, refresh = refresh, quiet = quiet)

  higher <- read_oa_table(
    idx_dir,
    pattern = getOption("tidyscotcensus.index_pattern", "higher")
  )
  dz <- read_oa_table(dz_dir, pattern = NULL)

  out <- merge(higher, dz, by = "OA2022", all.x = TRUE,
               suffixes = c("", "_dz22"))
  out <- clean_lookup(out)
  out <- add_area_names(out, c(idx_dir, dz_dir))
  order_lookup_cols(out)
  setkeyv(out, "OA2022")
  out[]
}

#' What the lookup columns are
#'
#' Describes every column that [census_lookup()] returns, so you can find
#' the geography you want without downloading anything. Give either the
#' `label` or the NRS `column` name to [census_add_geography()].
#'
#' @return A data.table with one row per lookup column: `label` (a plain
#'   name, e.g. `hscp`), `column` (the NRS name, e.g. `IA2019`, which is
#'   what appears in the data), `description`, `has_name` (whether there's a
#'   matching `_name` column) and `default` (whether
#'   [census_add_geography()] adds it unless told otherwise).
#' @export
#' @examples
#' census_geographies()
census_geographies <- function() {
  meta <- geo_meta()
  data.table(
    label = meta$label,
    column = meta$column,
    description = meta$description,
    has_name = !is.na(meta$name_file),
    default = meta$label %chin% default_levels()
  )
}

#' Add higher geographies to census data
#'
#' Joins geography columns from [census_lookup()] onto census data by output
#' area, so you can filter or summarise by council, health board, HSCP, data
#' zone or any of the other geographies. Ask for them by plain label
#' (`"hscp"`) or by NRS column name (`"IA2019"`); either way the data gets
#' the NRS columns, `IA2019` and its name column `IA2019_name`.
#'
#' The default adds council area, health board, HSCP, and 2022 data zone and
#' intermediate zone. The data is one row per output area per variable, so
#' every extra column is repeated on a lot of rows: add only what you need.
#' If `data` already has any of the columns being added, they're replaced.
#'
#' @param data A data.table from [census_table()] or [tidy_census()], or
#'   anything with an `OA2022` column.
#' @param levels Geographies to add, by label or NRS column name, in any
#'   mix. See [census_geographies()] for both. `"all"` adds everything.
#' @param lookup A lookup from [census_lookup()]. Read from the cache (or
#'   downloaded) if you don't supply one.
#' @return `data` with the lookup columns joined on, as a new data.table.
#' @export
#' @examples
#' \dontrun{
#' dt <- census_table("UV601")
#'
#' # council area, health board, HSCP, data zone, intermediate zone
#' census_add_geography(dt)
#'
#' # just HSCP and settlement: these two lines do the same thing
#' census_add_geography(dt, levels = c("hscp", "settlement"))
#' census_add_geography(dt, levels = c("IA2019", "CSETT2022"))
#' }
census_add_geography <- function(data,
                                 levels = c("council_area", "health_board",
                                            "hscp", "data_zone",
                                            "intermediate_zone"),
                                 lookup = census_lookup()) {
  checkmate::assert_data_frame(data)
  checkmate::assert_names(names(data), must.include = "OA2022")
  checkmate::assert_character(levels, min.len = 1L, any.missing = FALSE)
  checkmate::assert_data_frame(lookup)
  checkmate::assert_names(names(lookup), must.include = "OA2022")

  all_names <- names(lookup)
  available <- setdiff(all_names, c("OA2022", grep("_name$", all_names,
                                                   value = TRUE)))
  if ("all" %in% levels) {
    levels <- available
  }
  levels <- labels_to_columns(levels)
  unknown <- setdiff(levels, available)
  if (length(unknown) > 0L) {
    stop("Unknown geography: ", paste(unknown, collapse = ", "),
         ". See census_geographies() for the labels and NRS column names.",
         call. = FALSE)
  }

  # each level, followed by its name column if there is one
  keep <- unlist(lapply(levels, function(l) {
    intersect(c(l, paste0(l, "_name")), all_names)
  }))
  lk <- as.data.table(lookup)[, c("OA2022", keep), with = FALSE]

  # if data already has some of these columns (from an earlier call),
  # replace them rather than ending up with .x and .y copies
  data <- as.data.table(data)
  already <- intersect(keep, names(data))
  if (length(already) > 0L) {
    data <- data[, setdiff(names(data), already), with = FALSE]
  }
  merge(data, lk, by = "OA2022", all.x = TRUE, sort = FALSE)
}

# Internal --------------------------------------------------------------------

# Keep in step with the default for `levels` in census_add_geography(),
# which is written out in full so it shows in the help page.
default_levels <- function() {
  c("council_area", "health_board", "hscp", "data_zone", "intermediate_zone")
}

# Turn plain labels (any case) into NRS column names. Anything that isn't a
# label is passed through unchanged, so NRS names work as they are.
labels_to_columns <- function(levels) {
  meta <- geo_meta()
  idx <- match(tolower(levels), meta$label)
  levels[!is.na(idx)] <- meta$column[idx[!is.na(idx)]]
  unique(levels)
}

# Every column NRS provides, in the order census_lookup() returns them, with
# a plain label, a description from the NRS Census 2022 index file
# specification, and the file holding its names, if there is one.
geo_meta <- function() {
  data.table(
    label = c(
      "council_area", "health_board", "hscp", "data_zone",
      "intermediate_zone", "data_zone_2011", "intermediate_zone_2011",
      "ward", "settlement", "locality", "island_group", "national_park",
      "civil_parish", "scottish_parliament_constituency",
      "scottish_parliament_region", "uk_parliament_constituency", "itl2",
      "itl3", "simd_rank", "master_postcode", "easting", "northing",
      "area_hectares", "area_sq_km"
    ),
    column = c(
      "CA2019", "HBA2019", "IA2019", "DZ22", "IZ22", "DZ2011", "IZ2011",
      "EW2022", "CSETT2022", "CLOC2022", "ISLG2022", "NP2010", "CP1930",
      "SPC2021", "SPR2021", "UKPC2005", "ITL2_21", "ITL3_21",
      "SIMD2020", "MasterPC", "Easting", "Northing", "Hect", "SqKM"
    ),
    description = c(
      "Council area (2019)",
      "Health board area (2019)",
      "Integration authority, also known as health and social care partnership (2019)",
      "Data zone (2022)",
      "Intermediate zone (2022)",
      "Data zone (2011)",
      "Intermediate zone (2011)",
      "Electoral ward (2022)",
      "Census settlement (2022). NA outside settlements",
      "Census locality (2022). NA outside localities",
      "Census island group (2022)",
      "National park (2010). NA outside national parks",
      "Civil parish (1930)",
      "Scottish Parliament constituency (2021)",
      "Scottish Parliament region (2021)",
      "UK Parliament constituency (2005)",
      "International Territorial Level 2 (2021)",
      "International Territorial Level 3 (2021)",
      "SIMD 2020 rank of the 2011 data zone: 1 is the most deprived, 6976 the least",
      "Master postcode: the postcode closest to the population-weighted centre of the output area",
      "Easting of the master postcode (British National Grid, metres)",
      "Northing of the master postcode (British National Grid, metres)",
      "Area of the output area in hectares",
      "Area of the output area in square kilometres"
    ),
    name_file = c(
      "Council Area 2019 Lookup.csv",
      "Health Board Area 2019 Lookup.csv",
      "Integration Authority 2019 Lookup.csv",
      "DZ22_Lookup.csv",
      "IZ22_Lookup.csv",
      "Data Zone 2011 Lookup.csv",
      "Intermediate Zone 2011 Lookup.csv",
      "Electoral Ward 2022 Lookup.csv",
      "Census Settlement 2022 Lookup.csv",
      "Census Locality 2022 Lookup.csv",
      "Island Group 2022 Lookup.csv",
      "National Park 2010 Lookup.csv",
      "Civil Parish 1930 Lookup.csv",
      "Scottish Parliamentary Constituency 2021 Lookup.csv",
      "Scottish Parliamentary Region 2021 Lookup.csv",
      "UK Parliamentary Constituency 2005 Lookup.csv",
      "ITL 2021 Level 2 Lookup.csv",
      "ITL 2021 Level 3 Lookup.csv",
      NA, NA, NA, NA, NA, NA
    )
  )
}

# Text that isn't valid UTF-8 is converted (see to_utf8()); blank codes
# become NA; rank, grid reference and area columns become numbers.
clean_lookup <- function(lk) {
  for (col in names(lk)) {
    if (is.character(lk[[col]])) {
      set(lk, j = col, value = to_utf8(lk[[col]]))
      set(lk, i = which(lk[[col]] %chin% ""), j = col, value = NA_character_)
    }
  }
  for (col in intersect(c("SIMD2020", "Easting", "Northing", "Hect", "SqKM"),
                        names(lk))) {
    set(lk, j = col, value = as.numeric(lk[[col]]))
  }
  lk
}

# Add a <code>_name column for each geography that has an NRS name file.
# Each name file has the code in its first column and the name in its
# second. Some name files are Latin-1, so names go through to_utf8().
add_area_names <- function(lk, dirs) {
  files <- unlist(lapply(dirs, list_csvs), use.names = FALSE)
  meta <- geo_meta()
  meta <- meta[!is.na(meta$name_file) & meta$column %chin% names(lk)]

  for (i in seq_len(nrow(meta))) {
    col <- meta$column[i]
    f <- files[tolower(basename(files)) == tolower(meta$name_file[i])]
    if (length(f) != 1L) {
      warning("No name lookup found for ", col, " (expected '",
              meta$name_file[i], "'), so ", col, "_name is left out.",
              call. = FALSE)
      next
    }
    nm <- fread(f, colClasses = "character", select = 1:2)
    name_col <- paste0(col, "_name")
    lk[, (name_col) := to_utf8(nm[[2L]])[match(lk[[col]], nm[[1L]])]]
  }
  lk
}

# OA2022 first, then each geography followed by its name, then the extras,
# then anything NRS adds in future.
order_lookup_cols <- function(lk) {
  wanted <- unlist(lapply(geo_meta()$column, function(col) {
    c(col, paste0(col, "_name"))
  }))
  first <- c("OA2022", intersect(wanted, names(lk)))
  setcolorder(lk, c(first, setdiff(names(lk), first)))
  invisible(lk)
}

# Find the CSV in `dir` that has a column of 2022 output area codes
# (S00 followed by 6 digits), optionally narrowed by a file name pattern.
read_oa_table <- function(dir, pattern = NULL) {
  csvs <- list_csvs(dir)
  if (!is.null(pattern)) {
    csvs <- csvs[grepl(pattern, basename(csvs), ignore.case = TRUE)]
  }

  oa_cols <- vapply(csvs, find_oa_col, character(1), USE.NAMES = FALSE)
  hits <- csvs[!is.na(oa_cols)]

  if (length(hits) != 1L) {
    stop(
      "Expected 1 output area lookup file in ", dir, ", found ",
      length(hits), ".\nFiles: ",
      paste(basename(list_csvs(dir)), collapse = ", "),
      "\nSet options(tidyscotcensus.index_pattern = \"...\") to pick one.",
      call. = FALSE
    )
  }

  oa_col <- oa_cols[!is.na(oa_cols)]
  dt <- fread(hits, colClasses = "character")
  setnames(dt, oa_col, "OA2022")
  dt
}

find_oa_col <- function(file) {
  head_dt <- tryCatch(
    fread(file, nrows = 20L, colClasses = "character"),
    error = function(e) NULL
  )
  if (is.null(head_dt) || nrow(head_dt) == 0L) {
    return(NA_character_)
  }
  is_oa <- vapply(head_dt, function(x) all(grepl(oa_pattern, x)),
                  logical(1))
  if (!any(is_oa)) {
    return(NA_character_)
  }
  names(head_dt)[which(is_oa)[1L]]
}
