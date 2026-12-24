# tidyscotcensus

[![R-universe](https://johnmackintosh.r-universe.dev/badges/tidyscotcensus)](https://johnmackintosh.r-universe.dev/tidyscotcensus)
[![R CMD check](https://github.com/johnmackintosh/tidyscotcensus/actions/workflows/check.yaml/badge.svg)](https://github.com/johnmackintosh/tidyscotcensus/actions/workflows/check.yaml)

Scotland's Census 2022 output area tables, tidied and ready to analyse in R, or saved to Parquet or DuckDB.

NRS publishes the output area tables as a zip of 71 CSV files.
Each table is laid out to be read, with title text at the top, column headings over up to 5 rows, and notes at the bottom.
To analyse them in R you'll want them in long format, and reshaping all 71 takes a fair bit of code.

tidyscotcensus downloads the files, tidies each table into one row per output area per variable, and adds council, health board, HSCP and other areas, so you can filter to the part of Scotland you want.

The [website](https://johnmackintosh.github.io/tidyscotcensus/) has the help pages and a [getting started guide](https://johnmackintosh.github.io/tidyscotcensus/doc/tidyscotcensus.html).
To look at the data without writing code, try the [census explorer](https://scotland-census-explorer.netlify.app/).

## Install

From R-universe:

```r
install.packages(
  "tidyscotcensus",
  repos = c("https://johnmackintosh.r-universe.dev", "https://cloud.r-project.org")
)
```

Parquet output needs {nanoparquet}, which is dependency free. DuckDB output needs {DBI} and {duckdb}.

## Quick start

```r
library(tidyscotcensus)

# 1. find a table
tabs <- census_tables()
tabs[grepl("health", title, ignore.case = TRUE)]

# 2. retrieve it
dt <- census_table("UV302")

# 3. add council, health board, HSCP, data zone and intermediate zone
dt <- census_add_geography(dt)

# 4. percentage in each category, for each HSCP in NHS Lothian
lothian <- dt[HBA2019_name == "Lothian" & is_total == FALSE,
              .(n = sum(value_num, na.rm = TRUE), total = sum(total, na.rm = TRUE)),
              by = .(IA2019_name, category)]
lothian[, pct := 100 * n / total]
```

The same with dplyr:

```r
library(dplyr)

census_table("UV302") |>
  census_add_geography() |>
  filter(HBA2019_name == "Lothian", !is_total) |>
  summarise(n = sum(value_num, na.rm = TRUE),
            total = sum(total, na.rm = TRUE),
            .by = c(IA2019_name, category)) |>
  mutate(pct = 100 * n / total)
```

The first run downloads the NRS files and saves them on your computer. After that it's quick.

## What a table looks like

`census_table()` returns one row per output area for each column of the published table.
These are the columns you'll use most:

| column | |
|---|---|
| `OA2022` | 2022 output area code |
| `category` | the category for the row |
| `is_total` | `TRUE` on the total rows, e.g. "All people" |
| `value_num` | the count, as a number |
| `total` | the matching total, so percentages don't need a join |

`?census_table` lists every column, and explains how the totals work in tables also broken down by age, like UV210b.

In data.table, leave out the total rows with `dt[!(is_total)]` or `dt[is_total == FALSE]`.
`dt[!is_total]` doesn't work, because data.table reads it as a join.

## Adding areas

By default, `census_add_geography()` adds council area, health board, HSCP, 2022 data zone and 2022 intermediate zone, each as a code and a name, e.g. `CA2019` and `CA2019_name`.
The codes use the standard NRS column names, so they'll join to other datasets.

For other areas, such as settlement, electoral ward or SIMD 2020 rank, look them up with `census_geographies()` and pass the ones you want to `levels`:

```r
census_geographies()
dt <- census_add_geography(census_table("UV302"), levels = c("hscp", "ward"))
```

## Lots of tables

`census_table()` works on one table at a time, in memory.
To save several tables, or all 71, use `census_export()`:

```r
res <- census_export(lookup = TRUE)                           # all 71, Parquet and DuckDB
res <- census_export(c("UV302", "UV402"), format = "parquet") # just some
res$errors                                                    # any tables that failed
```

Then query the DuckDB file, e.g. the percentage in each category of UV302 for each HSCP in NHS Tayside:

```r
con <- DBI::dbConnect(duckdb::duckdb(dbdir = res$duckdb, read_only = TRUE))
DBI::dbGetQuery(con, "
  SELECT l.IA2019_name, c.category,
         round(100 * sum(c.value_num) / sum(c.total), 1) AS pct
  FROM census_data c
  JOIN oa_lookup l USING (OA2022)
  WHERE c.Code = 'UV302' AND NOT c.is_total AND l.HBA2019_name = 'Tayside'
  GROUP BY ALL
  ORDER BY ALL
")
DBI::dbDisconnect(con)
```

## Things to know about the data

- NRS added a small amount of noise to the counts to protect privacy (cell key perturbation). Small counts won't always add up across tables, and a category can come out a few above its total, so a percentage can go slightly over 100.
- NRS puts each output area in the larger area its centre point falls in. Totals added up from output areas can differ slightly from figures NRS publishes for councils or health boards.
- UV608 has a single output area as published, so it gives a warning.
- UV211b's code is `Uv211b`, with a lower-case "v", as published. `census_table("UV211b")` still finds it, but filtering on `Code` needs `"Uv211b"`.
- If a download fails, the file may have a new link on the NRS website. `?census_tables` and `?census_lookup` explain how to use the new link.

## Licence and attribution

{tidyscotcensus} isn't affiliated with or endorsed by National Records of Scotland.

The R code is MIT.
The package doesn't bundle any census data - it makes it easier to download and analyse it.

The census tables and geography lookups are published by National Records of Scotland.
The census tables are from Scotland's Census website ([scotlandscensus.gov.uk](https://www.scotlandscensus.gov.uk)).
The geography lookups are from the NRS website ([nrscotland.gov.uk](https://www.nrscotland.gov.uk)).
Thanks to NRS for publishing the tables at output area level under an open licence.

They're published under the [Open Government Licence v3.0](https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/), which requires an attribution wherever you use or publish the data.
NRS asks for this statement on its index and lookup products, and it also suits the census tables:

> Contains NRS data © Crown copyright and database right [year]. Licensed under the Open Government Licence v3.0.

Use the year of the release you're working with. The 2022 census output area tables are marked Crown copyright 2024.

`tidy_census()` reshapes the tables, so anything you publish using this package is an adaptation of the NRS data.
Saying "Adapted from data from National Records of Scotland" alongside the statement above makes that clear.
