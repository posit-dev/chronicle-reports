# Usage report: shared SQL

This directory holds the SQL, manifest, DuckDB version pin and golden test cases for the usage report. The R package (`chronicle_usage_data()`) and the private usage sender program both use them, so both produce the same numbers. Go code here (`usage.go`) embeds the files so the sender can import them as the module `github.com/posit-dev/chronicle-reports/inst/usage`.

## Files

- `sql/*.sql`: one query per output table
- `manifest.json`: the output tables and the input datasets (view name, kind, path, columns, types, defaults)
- `DUCKDB_VERSION`: the DuckDB core version the sender ships and CI uses for the R golden test
- `testdata/<case>/`: golden cases, each with `case.json`, `expected.json` and `data/`

## Runner contract

The runner's DuckDB must have the ICU and parquet extensions built in (the SQL uses `date_trunc` and `epoch` on `TIMESTAMPTZ`), and must not download extensions at run time.

Each runner, R or Go, does the following before it runs the SQL:

1. Runs `SET TimeZone = 'UTC'`, so month boundaries are UTC whatever the host's time zone.
2. For each manifest entry, finds the dataset under the base path (`<base>/<kind>/v2/<path>/`). If it does not exist, or has no Parquet files, creates an empty view with the listed columns and types.
3. Otherwise creates a view with the manifest's view name that selects exactly the listed columns, cast to the listed types. Curated datasets get `date` from their hive partition (`date=YYYY-MM-DD`). Daily datasets need no partition columns, because the SQL filters them on `timestamp`. Chronicle writes `timestamp` in nanoseconds. Runners read it at nanosecond precision and cast it to `TIMESTAMPTZ`. DuckDB rounds to the nearest microsecond in that cast, so a runner on another engine must round the same way. A runner may skip daily files whose `YYYY/MM/DD` directory is before the window, and curated files whose `date=` partition is before the day before the window (`first_month - 1 day`). Curated files from that day must be kept: `servers.sql` reads heartbeats from it so the first 5-minute window of the report has its predecessor. The SQL applies its own date bounds, so skipping is only an optimization.
4. Fills any listed column the data lacks with the manifest default. This applies per file: after a Chronicle upgrade, older files may lack a column that newer files have, and only the rows from the older files get the default. A runner must not take one file's schema for the whole dataset. How a runner does this depends on its reader. With `read_parquet(..., union_by_name = true)`, it selects `COALESCE(column, default)` for a column that at least one file has, or the column alone when the column has no default. For a column that no file has, it selects the default as a typed literal, or a typed `NULL` when there is no default, because `read_parquet` raises a binder error for a column that no file has. With a reader that supplies every schema column and fills it with `NULL` in files that lack it, such as an arrow dataset opened with an explicit schema, `COALESCE(column, default)` (or the column alone when there is no default) is enough for every column. The R runner works this second way. Either way, because of the `COALESCE`, a `NULL` value in a file that has the column also gets the default.
5. Creates a one-row table `usage_window(first_month DATE, last_month DATE, as_of DATE)`. `first_month` and `last_month` are each the first day of a month. `as_of` is the day the data is taken as of: `servers` runs through the day before it, and heartbeats whose `date=` partition is after it are ignored. The R runner sets `as_of` to `today`, the same date it derives `last_month` from. A runner that reports `servers` through day D sets `as_of` = D + 1. `as_of` may fall after `last_month`. The sender uses the 1st of the month after `last_month`. The SQL reads these values from this table rather than from bound parameters, because the DuckDB command-line program cannot bind parameters.

The SQL returns exactly the columns of the tables in `usage_empty_tables()` (`R/usage_data.R`), in the same order, and ends with `ORDER BY ALL`, so both runners get the same row order. Every `month` and `date` column is a `DATE`. Month formatting and JSON writing stay in each runner.

## Golden cases

The `expected.json` files come only from `data-raw/usage-golden.R`. Do not edit them by hand.

## Tags

The Go module is tagged `inst/usage/vX.Y.Z`. Bump the minor version for a change to the SQL or manifest, and the patch version for a change to test data only.

## Review

A change here changes the numbers the sender reports to Posit. Review it against the sender's anti-goals before merging.
