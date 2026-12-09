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
expect_equal(names(dt), c("OA2022", "Code", "variable",
                          "header_1", "header_2", "header_3", "header_4", "header_5",
                          "value", "value_num"))
expect_equal(nrow(dt), 36L) # 12 output areas x 3 variables
expect_equal(unique(dt$Code), "UV999")
expect_equal(length(unique(dt$OA2022)), 12L)

# multi-row header joined, trailing underscores stripped
expect_equal(sort(unique(dt$variable)),
             c("Sex All people", "Sex Female", "Sex Male"))

# and kept apart in the header columns, top row first
expect_equal(unique(dt$header_1), "Sex")
expect_equal(sort(unique(dt$header_2)), c("All people", "Female", "Male"))
expect_true(all(is.na(dt$header_3)))
expect_true(all(is.na(dt$header_5)))
# header labels line up with the joined name on every row
expect_equal(dt$variable, paste(dt$header_1, dt$header_2))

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

# one header row: header_1 is the same as variable, the rest are NA
expect_equal(pad$header_1, pad$variable)
expect_true(all(is.na(pad$header_2)))

# UV997-crosstab.csv mimics UV210b: padded lines, a header row that's blank
# all the way across, then two header rows crossing a language group with
# an age band (including "Mar-15").
td_ct <- file.path(tempdir(), "tsc-tidy-crosstab")
dir.create(td_ct, showWarnings = FALSE)
f_ct <- file.path(td_ct, "UV997 - Cross-tab test table.csv")
expect_true(file.copy("UV997-crosstab.csv", f_ct, overwrite = TRUE))

ct <- as.data.frame(tidy_census(f_ct))

expect_equal(nrow(ct), 72L) # 12 output areas x 6 columns
expect_true(all(grepl("^S00[0-9]{6}$", ct$OA2022)))

# the blank header row is dropped, so the two real rows are header_1 and 2
expect_equal(sort(unique(ct$header_1)),
             c("All people aged 3 and over", "Speaks English well"))
expect_equal(sort(unique(ct$header_2)),
             c("16 - 24", "3 - 15", "All people aged 3 and over"))
expect_true(all(is.na(ct$header_3)))
expect_false(any(ct$header_1 == "", na.rm = TRUE))
expect_equal(ct$variable, paste(ct$header_1, ct$header_2))

# the denominator join: each "Speaks English well" cell against the total
# for the same output area and age band
tot <- ct[ct$header_1 == "All people aged 3 and over",
          c("OA2022", "header_2", "value_num")]
names(tot)[3] <- "denom"
cells <- ct[ct$header_1 == "Speaks English well", ]
m <- merge(cells, tot, by = c("OA2022", "header_2"))
expect_equal(nrow(m), 36L) # 12 output areas x 3 age groups, each matched
expect_true(all(m$value_num <= m$denom, na.rm = TRUE))
sel <- m$OA2022 == "S00135307" & m$header_2 == "16 - 24"
expect_equal(m$value_num[sel], 0)
expect_equal(m$denom[sel], 5)
expect_equal(sum(is.na(ct$value_num)), 1L) # the one "-" cell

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
