# tidyscotcensus

Scotland's Census 2022 output area tables, in long format, in Parquet or DuckDB.

NRS publishes the output area topic tables as a zip of 71 CSV files. 
They're wide, with lines of title text at the top, column headers split over up to 5 rows, and extra lines of notes at the bottom. 
Reading one is a faff, trying to do all 71 is not straightforward.

This package downloads the files, tidies them into one row per output area per variable, and writes them somewhere you can query.
It also builds a lookup from the output areas to data zone, intermediate zone, council, health board and HSCP, so you can filter the data as required.

## Install

From R-universe:

```r
install.packages(
  "tidyscotcensus",
  repos = c("https://johnmackintosh.r-universe.dev", "https://cloud.r-project.org")
)
```

Parquet files need {nanoparquet}, which is dependency free. DuckDB output requires {DBI} and {duckdb}.


## Getting started

Every census table is published at output area level: one row for each of Scotland's 46,363 output areas. 
The original tables don't easily allow you to determine which council, HSCP or data zone an output area is in. 
The output area code column (`OA2022`) is the key to joining to the separate NRS lookup file.  
With this additional information you can easily home in on the area of Scotland that interests you.


`census_tables()` lists the 71 tables with their code and title. 
The first time you use this function it downloads the NRS zip and caches it - subsequent queries hit the cache, so results are almost instant. 
Use the `code` column (e.g. `UV601`) with the other package functions.


### 1. View the tables

```r
library(tidyscotcensus)

census_tables()
tabs <- census_tables() 
tabs[grepl("Economic", title)] 
```
### 2. Obtain a specific table

```r
dt <- census_table("UV601")
```

This returns the table in long format, one row per output area per variable:

| column | |
|---|---|
| `OA2022` | 2022 output area code |
| `Code` | table code, e.g. `UV601` |
| `variable` | the column heading, with NRS's multi-row headers joined into one name |
| `header_1` to `header_5` | the same header rows kept separate, top row first. Levels a table doesn't use are `NA` |
| `category` | the label from the header row that holds the categories |
| `is_total` | `TRUE` on the total rows, e.g. "All people" |
| `value` | the value as published (character vector) |
| `value_num` | the value as a number. NRS marks suppressed or nil cells with `-`; those are `NA` here |
| `total` | the total for the same output area, so percentages don't need a join |

Every row contains its relevant total value, so a percentage is straightforward to derive.
With dplyr:

```r
library(dplyr)

census_table("UV302") |>
  filter(!is_total) |>
  mutate(pct = 100 * value_num / total)
```

With data.table:

```r
dt <- census_table("UV302")
dt[is_total == FALSE, pct := 100 * value_num / total]
```

The same code works for tables that cross two variables, like UV210b (English language skills by age). 
There, `category` is the language skill, `header_2` is the age band, and `total` is the total for that age band, not the whole output area.

The category row is worked out from the headers: it's the first header row that varies and isn't age bands. 
It suggested that you quickly check `category` and `total` on a table you haven't used before.
If the total cell was suppressed, `total` is `NA`.

### 3. Add the geography

```r
dt <- census_add_geography(dt)
```

This adds council area, health board, HSCP, 2022 data zone and 2022 intermediate zone, each as a code and name:

| OA2022 | CA2019 | CA2019_name | HBA2019 | HBA2019_name | IA2019 | IA2019_name | ... |
|---|---|---|---|---|---|---|---|
| S00135307 | S12000033 | Aberdeen City | S08000020 | Grampian | S37000001 | Aberdeen City | ... |

The column names are the standard NRS ones, for ease of joining to other datasets. 
 
`census_geographies()` lists every geography with a plain label and a description.
Additional geographies include electoral wards, settlements, localities, constituencies, SIMD 2020 rank and output area size. 
You can ask for a geography by label or by NRS name:

```r
census_geographies()

# these two do the same thing, and both add IA2019, IA2019_name, CSETT2022 and CSETT2022_name
hscp <- census_add_geography(census_table("UV601"), levels = c("hscp", "settlement"))
hscp <- census_add_geography(census_table("UV601"), levels = c("IA2019", "CSETT2022"))
```

Then filter or summarise as usual:

```r
dt[IA2019_name == "Highland", .(total = sum(value_num, na.rm = TRUE)), by = variable]
```

`census_lookup()` gives you the whole lookup on its own, one row per output area.

### 4. Two or more tables

Steps 2 and 3 work on one table at a time in memory. To compare across tables, or query all of Scotland, export them instead:

```r
res <- census_export(format = "duckdb", lookup = TRUE)          # all 71 tables
res <- census_export(c("UV601", "UV602"), format = "parquet")   # just some
res$errors                                                      # any export failures are logged here. 
```

DuckDB output is one database with a `census_data` table holding everything, plus an `oa_lookup` table if `lookup = TRUE`:

```r
con <- DBI::dbConnect(duckdb::duckdb(dbdir = res$duckdb, read_only = TRUE))
DBI::dbGetQuery(con, "
  SELECT l.IA2019_name, c.variable, sum(c.value_num) AS total
  FROM census_data c
  JOIN oa_lookup l USING (OA2022)
  WHERE c.Code = 'UV601' AND l.CA2019_name = 'Highland'
  GROUP BY ALL
  ORDER BY ALL
")
DBI::dbDisconnect(con)
```

Parquet output is one file per table, using the table code as the file name. 
Read one with `nanoparquet::read_parquet()`, or query them all at once with DuckDB's `read_parquet('path/to/parquet/*.parquet')`. 
Exporting a table again replaces it.

### The rest

- `tidy_census("UV601 - Economic activity.csv")` tidies any NRS output area CSV you may have previously downloaded manually. 
It's the main function driving `census_table()`.

- `census_cache_dir()` shows where downloads and exports are kept, and `census_cache_clear()` deletes them. 
Point the cache somewhere else with `options(tidyscotcensus.cache_dir = "...")`.

## Things to know about the data

- NRS applied cell key perturbation to the 2022 census outputs, so small counts carry some noise and won't always add up across tables.
- The same noise means a category can come out a few above its `total` (by up to 7 in these tables), so a percentage can go slightly over 100. It happens most in small cells, like single age bands in an output area.
- Output covers all of Scotland. Add geographies using the lookup for easier filtering.
- NRS assigns each output area to a higher area by where its centre point falls. Totals built up from output areas can differ slightly from figures published for council areas or health boards directly.
- The files aren't all built the same way. Some (UV210b, UV601, UV602) pad their title and note lines with commas to the full width of the table. `tidy_census()` keeps only rows that start with an output area code, so those lines don't end up in the data.
- In UV210b, the age band "3 - 15" was originally published as `Mar-15` (possibly an Excel issue?). `tidy_census()` puts it back to `3 - 15`.
- UV211b is published with a lower-case "v" in its file name, so its `Code` is `Uv211b`. `census_table("UV211b")` still finds it, but filtering on `Code` needs `"Uv211b"`. It's left as NRS published it.
- UV608 at output area level contains a single output area and a single value, as published. 
`tidy_census()` warns about any table with fewer than 46,363 output areas, as such, warnings for UV608 are expected.
- `census_export()` logs any table that fails and carries on with the rest.
- NRS download links change when files are republished. If a download fails, find the new link and set the matching option (`tidyscotcensus.topic_url`, `tidyscotcensus.index_url`, `tidyscotcensus.dz_iz_url`).

## Licence and attribution

{tidyscotcensus} isn't affiliated with or endorsed by National Records of Scotland.

The R code is MIT.
The package doesn't bundle any census data - it makes it easier to download and analyse it. 


The census tables and geography lookups are published by National Records of Scotland. 
The census tables are from Scotland's Census website ([scotlandscensus.gov.uk](https://www.scotlandscensus.gov.uk)).
The geography lookups are from the NRS website ([nrscotland.gov.uk](https://www.nrscotland.gov.uk)). 

The census tables and lookups are published under the [Open Government Licence v3.0](https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/).
This requires an attribution wherever you use or publish the data.

NRS asks for this statement on its index and lookup products, and it is also suited to the census tables:

> Contains NRS data © Crown copyright and database right [year]. Licensed under the Open Government Licence v3.0.

Use the year of the release you're working with. The 2022 census output area tables are marked Crown copyright 2024.

`tidy_census()` reshapes and tidies the tables so anything you publish from this package is an adaptation of the NRS data. 
Saying "Adapted from data from National Records of Scotland" alongside the statement above makes that clear.