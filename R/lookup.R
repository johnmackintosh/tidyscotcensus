#' Retrieve the output area lookup
#'
#' Retrieves the NRS lookup that shows which council, health board, HSCP, data
#' zone and intermediate zone each 2022 output area belongs to, along with
#' other areas such as settlement and electoral ward. There's one row per
#' output area.
#'
#' You don't usually need to call this yourself, because
#' [census_add_geography()] uses it for you. Call it to work with the lookup
#' on its own, to join it to other data, or to retrieve it once and reuse it
#' across several tables.
#'
#' The first time you run it, it downloads two NRS files and saves them on
#' your computer. After that it uses the saved copies.
#'
#' Columns use the standard NRS names, e.g. `CA2019` for council area, and
#' most areas also have a name column, e.g. `CA2019_name`.
#' [census_geographies()] describes every column.
#'
#' @section Notes:
#' * NRS puts each output area in the larger area that its centre point
#'   falls in. So totals you add up from output areas can differ slightly
#'   from figures NRS publishes for a council or health board directly.
#' * Codes are text. `SIMD2020`, `Easting`, `Northing`, `Hect` and `SqKM`
#'   are numbers.
#' * Where an output area isn't in any area of a type, e.g. it's outside any
#'   settlement, the code is `NA`.
#'
#' @section If the download fails:
#' NRS changes its download links when it republishes files. Find the new
#' link and set the matching option, then try again:
#' * `options(tidyscotcensus.index_url = "the new link")` for the Census
#'   2022 index zip.
#' * `options(tidyscotcensus.dz_iz_url = "the new link")` for the output
#'   area to data zone and intermediate zone lookup.
#'
#' If the index zip downloads but its file names have changed, set
#' `options(tidyscotcensus.index_pattern = "...")` to a regular expression
#' that matches the name of the output area to higher area file.
#'
#' @param refresh Set to `TRUE` to download the files again, even if you
#'   already have saved copies.
#' @param quiet Set to `TRUE` to hide the download progress bar.
#' @return A data.table with one row for each of the 46,363 output areas,
#'   sorted by `OA2022`.
#' @seealso [census_geographies()] for what each column is,
#'   [census_add_geography()] to add areas to census data.
#' @export
#' @examples
#' \dontrun{
#' lk <- census_lookup()
#'
#' # output areas in each HSCP within NHS Grampian
#' lk[HBA2019_name == "Grampian", .N, by = IA2019_name]
#'
#' # the same for NHS Tayside, with dplyr
#' library(dplyr)
#' lk |> filter(HBA2019_name == "Tayside") |> count(IA2019_name)
#'
#' # data zones and intermediate zones in Fife
#' lk[CA2019_name == "Fife",
#'    .(data_zones = uniqueN(DZ22), intermediate_zones = uniqueN(IZ22))]
#'
#' # retrieve the lookup once and reuse it for several tables
#' uv302 <- census_add_geography(census_table("UV302"), lookup = lk)
#' uv402 <- census_add_geography(census_table("UV402"), lookup = lk)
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

#' List the areas you can add
#'
#' Lists every column in the output area lookup, with a short label and a
#' description, so you can pick the areas to add with
#' [census_add_geography()]. It doesn't download anything.
#'
#' Most columns are areas, such as council, settlement or electoral ward. A
#' few describe the output area itself: its SIMD 2020 rank, master postcode,
#' grid reference and size.
#'
#' @return A data.table with one row per lookup column:
#'   * `label`: a short name, e.g. `hscp`. Use this or `column` in
#'     [census_add_geography()].
#'   * `column`: the NRS column name, e.g. `IA2019`. This is the name you'll
#'     see in the data.
#'   * `description`: what the column is, from the NRS file specification.
#'   * `has_name`: `TRUE` if there's also a `_name` column, e.g.
#'     `IA2019_name`.
#'   * `default`: `TRUE` if [census_add_geography()] adds it when you don't
#'     set `levels`.
#' @seealso [census_add_geography()] to add the areas to census data.
#' @export
#' @examples
#' areas <- census_geographies()
#' areas
#'
#' # the areas added by default
#' areas[default == TRUE]
#'
#' \dontrun{
#' # add HSCP and electoral ward to a table
#' census_add_geography(census_table("UV302"), levels = c("hscp", "ward"))
#' }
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

#' Add council, HSCP and other areas to census data
#'
#' Adds the areas each output area belongs to, such as council, health
#' board, HSCP, data zone and intermediate zone, so you can filter or
#' summarise census data by them. Use it on a table from [census_table()].
#'
#' Each area comes as two columns: the NRS code (e.g. `CA2019`) and its name
#' (e.g. `CA2019_name`). The code columns use the standard NRS names, so
#' they'll join to other datasets that use them.
#'
#' By default it adds council area, health board, HSCP, 2022 data zone and
#' 2022 intermediate zone. Ask for others, such as settlement, locality or
#' electoral ward, with `levels`. [census_geographies()] lists them all.
#'
#' The data has a row for every output area and every column of the table,
#' so each area you add is repeated on a lot of rows. Add only the ones you
#' need. If `data` already has any of the columns being added, they're
#' replaced.
#'
#' @param data A table from [census_table()], or anything with an `OA2022`
#'   column.
#' @param levels The areas to add, by short label (e.g. `"hscp"`) or NRS
#'   column name (e.g. `"IA2019"`), in any mix. `"all"` adds every one.
#'   [census_geographies()] lists both.
#' @param lookup The output area lookup from [census_lookup()]. You only need
#'   this when adding areas to several tables: retrieve the lookup once and pass
#'   it in each time. Otherwise it's read from the saved copy, or downloaded
#'   the first time.
#' @return `data` with the area columns added, as a new data.table.
#' @seealso [census_geographies()] for the list of areas, [census_lookup()]
#'   for the lookup on its own.
#' @export
#' @examples
#' \dontrun{
#' uv302 <- census_table("UV302")
#'
#' # council, health board, HSCP, data zone and intermediate zone
#' dt <- census_add_geography(uv302)
#'
#' # Glasgow City: count and percentage for each category
#' gla <- dt[CA2019_name == "Glasgow City",
#'           .(n = sum(value_num, na.rm = TRUE), total = sum(total, na.rm = TRUE)),
#'           by = category]
#' gla[, pct := 100 * n / total]
#'
#' # the same with dplyr
#' library(dplyr)
#' dt |>
#'   filter(CA2019_name == "Glasgow City") |>
#'   summarise(n = sum(value_num, na.rm = TRUE),
#'             total = sum(total, na.rm = TRUE),
#'             .by = category) |>
#'   mutate(pct = 100 * n / total)
#'
#' # A table also broken down by age, like UV210b, has a column for every
#' # category in every age band, plus one for all ages. Grouping by category
#' # alone adds the age bands and the all-ages column together, so every
#' # person is counted twice. Add header_2 (the age band) to the grouping to
#' # keep each age band separate.
#' eng <- census_add_geography(census_table("UV210b"))
#' dun_age <- eng[CA2019_name == "Dundee City",
#'                .(n = sum(value_num, na.rm = TRUE), total = sum(total, na.rm = TRUE)),
#'                by = .(category, header_2)]
#' dun_age[, pct := 100 * n / total]
#'
#' # just HSCP and settlement: these two lines do the same thing
#' census_add_geography(uv302, levels = c("hscp", "settlement"))
#' census_add_geography(uv302, levels = c("IA2019", "CSETT2022"))
#'
#' # several tables: retrieve the lookup once and reuse it
#' lk <- census_lookup()
#' uv302 <- census_add_geography(census_table("UV302"), lookup = lk)
#' uv402 <- census_add_geography(census_table("UV402"), lookup = lk)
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
# specification, and the NRS file its names come from, where there is one.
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
# second. Some name files are Latin-1, these are converted to_utf8().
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
