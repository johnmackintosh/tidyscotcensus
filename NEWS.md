# tidyscotcensus 0.3.1

* New vignette, `vignette("tidyscotcensus")`, working through one table from download to percentages by HSCP, then saving tables to Parquet.
* New package website at <https://johnmackintosh.github.io/tidyscotcensus/>, built with litedown.
* No changes to any functions.

# tidyscotcensus 0.3.0

* `tidy_census()`, and so `census_table()` and `census_export()`, now return three more columns, so percentages don't need a join: `category` (the label from the header row that holds the categories), `is_total` (`TRUE` on the total rows) and `total` (the total for the same output area and the same values in every other header row). In a cross-tab like UV210b each age band gets its own total.
* Exported DuckDB files need deleting and exporting again, as the columns have changed.

# tidyscotcensus 0.2.0

* `tidy_census()`, and so `census_table()` and `census_export()`, now also return the header rows kept apart, as `header_1` (the top row) to `header_5`. In tables that cross two variables, like UV210b, this makes the right total for each cell easy to find. `variable` is unchanged. Header rows that are blank all the way across are dropped.
* Some NRS name files use Latin-1 encoding rather than UTF-8. tidyscotcensus read them as UTF-8, which broke Gaelic place names with accents and stopped `census_export(lookup = TRUE)` writing the lookup to DuckDB. Any text that isn't valid UTF-8 is now converted when it's read.
* DuckDB files exported by 0.1.0 don't have the new columns. Delete them and export again; exporting into an old file now says so plainly.

# tidyscotcensus 0.1.0

* First version, built from the [tidy-scotland-census](https://github.com/johnmackintosh/tidy-scotland-census) scripts.
* `census_tables()` lists the 71 output area topic tables, downloading the NRS zip on first use and caching it.
* `census_table()` returns one table by its code, tidied into long format.
* `census_export()` writes all or some tables to Parquet (with nanoparquet) or DuckDB. Exporting a table again replaces it.
* `census_lookup()` links output areas to council area, health board, HSCP, data zone, intermediate zone and other NRS geographies. It keeps the standard NRS column names and adds a `_name` column for each geography from the NRS name files.
* `census_geographies()` describes every lookup column, with a plain label for each (`council_area`, `hscp`, `settlement` and so on).
* `census_add_geography()` joins geographies onto census data. By default it adds council area, health board, HSCP, and 2022 data zone and intermediate zone; `levels` picks others, by plain label or NRS column name.
* `census_cache_dir()` and `census_cache_clear()` show and clear the download cache.
* `tidy_census()` tidies any NRS output area CSV. It keeps only rows that start with an output area code, so comma-padded title and note lines (UV210b, UV601, UV602) are dropped; puts the `Mar-15` age band in UV210b back to `3 - 15`; and warns when a table has fewer output areas than a complete table (UV608 has 1).
