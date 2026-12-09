# tidyscotcensus 0.0.0.9000

* First version, built from the [tidy-scotland-census](https://github.com/johnmackintosh/tidy-scotland-census) scripts.
* `census_tables()` lists the 71 output area topic tables, downloading the NRS zip on first use and caching it.
* `census_table()` returns one table by its code, tidied into long format.
* `census_export()` writes all or some tables to Parquet (with nanoparquet) or DuckDB. Exporting a table again replaces it.
* `census_lookup()` links output areas to council area, health board, HSCP, data zone, intermediate zone and other NRS geographies. It keeps the standard NRS column names and adds a `_name` column for each geography from the NRS name files.
* `census_geographies()` describes every lookup column, with a plain label for each (`council_area`, `hscp`, `settlement` and so on).
* `census_add_geography()` joins geographies onto census data. By default it adds council area, health board, HSCP, and 2022 data zone and intermediate zone; `levels` picks others, by plain label or NRS column name.
* `census_cache_dir()` and `census_cache_clear()` show and clear the download cache.
* `tidy_census()` tidies any NRS output area CSV. It keeps only rows that start with an output area code, so comma-padded title and note lines (UV210b, UV601, UV602) are dropped; puts the `Mar-15` age band in UV210b back to `3 - 15`; and warns when a table has fewer output areas than a complete table (UV608 has 1).
