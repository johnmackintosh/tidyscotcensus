# The fixtures have 12 output areas, so tell tidy_census() to expect 12
# rather than the 46,363 in a real table. Restored at the end of the file.
op <- options(tidyscotcensus.expected_oas = 12L)

# UV999-test.csv mimics a typical NRS output area file: 3 title lines, a
# 2-row header with an empty first cell, 12 output areas, one "-" cell and
# 8 note lines. It's stored without spaces in its name (portable file names)
# and copied to a temp folder under an NRS-style name, so the code comes
# from the name.
td <- file.path(tempdir(), "tsc-tidy")
dir.create(td, showWarnings = FALSE)
f <- file.path(td, "UV999 - Test table.csv")
expect_true(file.copy("UV999-test.csv", f, overwrite = TRUE))

dt <- tidy_census(f)

expect_inherits(dt, "data.table")
expect_equal(names(dt), c("OA2022", "Code", "variable", "value", "value_num"))
expect_equal(nrow(dt), 36L) # 12 output areas x 3 variables
expect_equal(unique(dt$Code), "UV999")
expect_equal(length(unique(dt$OA2022)), 12L)

# multi-row header joined, trailing underscores stripped
expect_equal(sort(unique(dt$variable)),
             c("Sex All people", "Sex Female", "Sex Male"))

# "-" kept in value, NA in value_num
sel <- dt$OA2022 == "S00135308" & dt$variable == "Sex Female"
expect_equal(dt$value[sel], "-")
expect_true(is.na(dt$value_num[sel]))
expect_equal(sum(is.na(dt$value_num)), 1L)

sel <- dt$OA2022 == "S00135307" & dt$variable == "Sex All people"
expect_equal(dt$value_num[sel], 10)

# no title or note text leaking into the data
expect_true(all(grepl("^S00[0-9]{6}$", dt$OA2022)))

# UV998-padded.csv mimics UV601 and UV210b: every line, titles and notes
# included, is padded with commas to the full width, so fread reads the
# whole file. It also has the "Mar-15" age band from UV210b.
td_pad <- file.path(tempdir(), "tsc-tidy-padded")
dir.create(td_pad, showWarnings = FALSE)
f_pad <- file.path(td_pad, "UV998 - Padded test table.csv")
expect_true(file.copy("UV998-padded.csv", f_pad, overwrite = TRUE))

pad <- tidy_census(f_pad)

expect_equal(nrow(pad), 36L)
expect_equal(length(unique(pad$OA2022)), 12L)
expect_true(all(grepl("^S00[0-9]{6}$", pad$OA2022)))
expect_equal(sum(is.na(pad$value_num)), 2L) # the two "-" cells, nothing else
expect_true(all(pad$value[is.na(pad$value_num)] == "-"))

# "Mar-15" put back to "3 - 15"
expect_equal(sort(unique(pad$variable)),
             c("16 - 24", "3 - 15", "All people aged 3 and over"))

# a table with fewer output areas than expected warns, and still returns
# the data
options(tidyscotcensus.expected_oas = 13L)
expect_warning(tidy_census(f), pattern = "12 output area")
short <- suppressWarnings(tidy_census(f))
expect_equal(nrow(short), 36L)
options(tidyscotcensus.expected_oas = 12L)
expect_silent(tidy_census(f))

# argument checks
expect_error(tidy_census(file.path(td, "no-such-file.csv")))
expect_error(tidy_census(f, collapse_sym = 1))

# dataset codes from file names
expect_equal(tidyscotcensus:::census_code("UV101a - Usual resident population.csv"), "UV101a")
expect_equal(tidyscotcensus:::census_code("some/path/UV101a - Title - with hyphen.csv"), "UV101a")
expect_equal(tidyscotcensus:::census_code("UV101a_title.csv"), "UV101a")

# listing tables and finding them by code
tabs <- tidyscotcensus:::list_tables_in(td)
expect_equal(tabs$code, "UV999")
expect_equal(tabs$title, "Test table")
expect_error(tidyscotcensus:::list_tables_in(file.path(td, "not-a-folder")))

found <- tidyscotcensus:::find_table_files(tabs, "uv999") # any case
expect_equal(basename(found), basename(f))
expect_error(tidyscotcensus:::find_table_files(tabs, c("UV999", "UV000")),
             pattern = "UV000")
expect_error(census_table(1))

options(op)
