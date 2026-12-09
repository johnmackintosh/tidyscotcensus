# offline: joining a lookup on. A small fake lookup with the default levels,
# their name columns and one extra.
dt <- data.frame(OA2022 = c("S00135307", "S00135308"), value = 1:2)
lk <- data.frame(
  OA2022 = c("S00135307", "S00135308"),
  CA2019 = "S12000017", CA2019_name = "Highland",
  HBA2019 = "S08000022", HBA2019_name = "Highland",
  IA2019 = "S37000016", IA2019_name = "Highland",
  DZ22 = "S01013482", DZ22_name = "Somewhere - 01",
  IZ22 = "S02002515", IZ22_name = "Somewhere",
  SIMD2020 = c(100, 200)
)

# one level brings its name column with it
out <- census_add_geography(dt, "IA2019", lookup = lk)
expect_equal(names(out), c("OA2022", "value", "IA2019", "IA2019_name"))
expect_equal(out$IA2019_name, c("Highland", "Highland"))

# the default: council, health board, HSCP, data zone, intermediate zone
out <- census_add_geography(dt, lookup = lk)
expect_equal(names(out),
             c("OA2022", "value",
               "CA2019", "CA2019_name", "HBA2019", "HBA2019_name",
               "IA2019", "IA2019_name", "DZ22", "DZ22_name",
               "IZ22", "IZ22_name"))

# an extra with no name column
out <- census_add_geography(dt, "SIMD2020", lookup = lk)
expect_equal(names(out), c("OA2022", "value", "SIMD2020"))

# adding to data that already has some of the columns replaces them
twice <- census_add_geography(census_add_geography(dt, lookup = lk),
                              c("IA2019", "SIMD2020"), lookup = lk)
expect_false(any(grepl("\\.(x|y)$", names(twice))))
expect_equal(sum(names(twice) == "IA2019"), 1L)
expect_true("SIMD2020" %in% names(twice))

# everything
out <- census_add_geography(dt, "all", lookup = lk)
expect_equal(ncol(out), ncol(dt) + ncol(lk) - 1L)

# plain labels work the same as NRS names, in any case and any mix
expect_equal(census_add_geography(dt, "hscp", lookup = lk),
             census_add_geography(dt, "IA2019", lookup = lk))
expect_equal(names(census_add_geography(dt, "HSCP", lookup = lk)),
             c("OA2022", "value", "IA2019", "IA2019_name"))
expect_equal(names(census_add_geography(dt, c("hscp", "IA2019"), lookup = lk)),
             c("OA2022", "value", "IA2019", "IA2019_name"))
expect_equal(names(census_add_geography(dt, "simd_rank", lookup = lk)),
             c("OA2022", "value", "SIMD2020"))

expect_error(census_add_geography(dt, "nope", lookup = lk),
             pattern = "census_geographies")
expect_error(census_add_geography(dt, "CA2019_name", lookup = lk))
expect_error(census_add_geography(data.frame(x = 1), lookup = lk))

# what the columns are
geo <- census_geographies()
expect_equal(names(geo),
             c("label", "column", "description", "has_name", "default"))
expect_equal(anyDuplicated(geo$column), 0L)
expect_equal(anyDuplicated(geo$label), 0L)
expect_equal(geo$column[geo$default],
             c("CA2019", "HBA2019", "IA2019", "DZ22", "IZ22"))
expect_equal(geo$label[geo$column == "IA2019"], "hscp")
# the default written out in census_add_geography() matches default_levels()
expect_equal(eval(formals(census_add_geography)$levels),
             tidyscotcensus:::default_levels())

# blank codes become NA, rank and area columns become numbers
raw <- data.table::data.table(
  OA2022 = c("S00135307", "S00135308"),
  CSETT2022 = c("S53000001", ""),
  SIMD2020 = c("0001", "6976"),
  SqKM = c("10.5", "2")
)
cl <- tidyscotcensus:::clean_lookup(raw)
expect_true(is.na(cl$CSETT2022[2]))
expect_equal(cl$SIMD2020, c(1, 6976))
expect_equal(cl$SqKM, c(10.5, 2))

# column order: OA2022, each code then its name, extras, then anything else
ord <- data.table::data.table(SqKM = 1, CA2019_name = "Highland",
                              OA2022 = "S00135307", Extra = "x",
                              CA2019 = "S12000017")
tidyscotcensus:::order_lookup_cols(ord)
expect_equal(names(ord), c("OA2022", "CA2019", "CA2019_name", "SqKM", "Extra"))

# names come from the NRS name files: code in column 1, name in column 2
td_names <- file.path(tempdir(), "tsc-names")
unlink(td_names, recursive = TRUE)
dir.create(td_names)
utils::write.csv(
  data.frame(CouncilArea2019Code = c("S12000017", "S12000033"),
             CouncilArea2019Name = c("Highland", "Aberdeen City")),
  file.path(td_names, "Council Area 2019 Lookup.csv"), row.names = FALSE
)
codes <- data.table::data.table(
  OA2022 = c("S00135307", "S00135308", "S00135309"),
  CA2019 = c("S12000033", "S12000017", NA),
  HBA2019 = "S08000020"
)

# HBA2019 has no name file in this folder, so it warns and carries on
expect_warning(tidyscotcensus:::add_area_names(data.table::copy(codes), td_names),
               pattern = "HBA2019_name")
named <- suppressWarnings(
  tidyscotcensus:::add_area_names(data.table::copy(codes), td_names)
)
expect_equal(named$CA2019_name, c("Aberdeen City", "Highland", NA))
expect_false("HBA2019_name" %in% names(named))

# a name file saved as Latin-1 (as some NRS ones are) comes out as UTF-8.
# The accented name is written with escapes so this file stays plain ASCII.
td_latin <- file.path(tempdir(), "tsc-latin1")
unlink(td_latin, recursive = TRUE)
dir.create(td_latin)
utf8_name <- "Le\u00f2dhas"
latin1_text <- iconv(paste0("IslandGroup2022Code,IslandGroup2022Name\n",
                            "S36000099,", utf8_name, "\n"),
                     from = "UTF-8", to = "latin1")
writeBin(charToRaw(latin1_text),
         file.path(td_latin, "Island Group 2022 Lookup.csv"))
islands <- data.table::data.table(OA2022 = "S00135307", ISLG2022 = "S36000099")
islands <- tidyscotcensus:::add_area_names(islands, td_latin)
expect_true(validUTF8(islands$ISLG2022_name))
expect_equal(islands$ISLG2022_name, utf8_name)

# text that's already fine is left alone
expect_equal(tidyscotcensus:::to_utf8(c("Highland", utf8_name, NA)),
             c("Highland", utf8_name, NA))

# offline: picking the output area file out of a folder of CSVs
td <- file.path(tempdir(), "tsc-lookup")
unlink(td, recursive = TRUE)
dir.create(td)
utils::write.csv(
  data.frame(OutputArea2022Code = c("S00135307", "S00135308"),
             DataZone2022Code = c("S01013482", "S01013482")),
  file.path(td, "oa22_dz22_iz22.csv"), row.names = FALSE
)
utils::write.csv(
  data.frame(Code = "S12000017", Name = "Highland"),
  file.path(td, "ca2019_names.csv"), row.names = FALSE
)

x <- tidyscotcensus:::read_oa_table(td)
expect_equal(names(x), c("OA2022", "DataZone2022Code"))
expect_equal(nrow(x), 2L)

# a pattern that matches nothing gives a useful error
expect_error(tidyscotcensus:::read_oa_table(td, pattern = "higher"),
             pattern = "Expected 1 output area lookup file")

# online: the real NRS files. Only runs with at_home() (e.g.
# tinytest::build_install_test()), never on R-universe or CRAN.
if (at_home()) {
  op <- options(tidyscotcensus.cache_dir = file.path(tempdir(), "tsc-cache"))
  real <- census_lookup(quiet = TRUE)
  expect_equal(nrow(real), 46363L) # 2022 output areas in Scotland
  expect_equal(anyDuplicated(real$OA2022), 0L)
  expect_equal(sum(grepl("_name$", names(real))), 18L) # one per name file
  expect_equal(unique(real$CA2019_name[real$CA2019 == "S12000017"]),
               "Highland")
  expect_true(is.numeric(real$SIMD2020))
  expect_true(all(real$SIMD2020 >= 1 & real$SIMD2020 <= 6976, na.rm = TRUE))
  expect_equal(names(real)[1:3], c("OA2022", "CA2019", "CA2019_name"))
  # every text column is valid UTF-8, so DuckDB will take it
  text_cols <- names(real)[vapply(real, is.character, logical(1))]
  expect_true(all(vapply(text_cols, function(col) {
    all(validUTF8(real[[col]][!is.na(real[[col]])]))
  }, logical(1))))
  options(op)
}
