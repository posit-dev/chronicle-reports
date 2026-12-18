# chronicle.reports (development version)

* Extended the `usage` report to include the servers running each day (a min-to-max band and a median per product ID), counted from Chronicle's heartbeats. Each product's servers card only appears when there is heartbeat data for it. This daily server count is included in the downloadable JSON file as well.
* `chronicle_usage_data()` now returns a `servers` table alongside the monthly summaries.
* `chronicle_sample_data()` now includes Connect and Workbench heartbeats (with an outage, a brief extra server and a churn day) for the servers chart.
* The `usage` report now follows the Posit brand: Open Sans and Source Code Pro (shipped with the app, so nothing is fetched from the web), the Posit logo, brand colors for text, cards, controls and chart series, and a focus ring that meets WCAG AA.
* `chronicle_usage_data()` now computes the usage report's monthly tables and its daily servers table with shared DuckDB SQL in `inst/usage/sql`, so other programs can compute the same numbers from the same Chronicle data. The results are the same as before, except that a content deployment whose `product_id` is missing now matches a content snapshot whose `product_id` is empty, and the reverse, so it gets that snapshot's content type. Both were already shown as "(unspecified)". chronicle.reports now imports `DBI` and `duckdb`.
* The usage JSON export now includes a `generator` field with the name and version of the package that wrote it.
* Fixed the usage report when older Chronicle data files lack `product_id` or `app_mode` and newer ones have them, as after upgrading Chronicle. The report read every file with the oldest file's columns, so it labelled all content hits, sessions and servers "(unspecified)" and all content types "unknown". Rows from newer files now keep their `product_id` and `app_mode`, and heartbeats from newer files keep their `product_id` for the servers chart.

# chronicle.reports 1.2.0

* Added the `usage` report, which shows monthly active users, content hits, content deployments and sessions started for the last 12 months, with every product ID as its own series. A download button exports the monthly counts as a small JSON file with no user or content details. `chronicle_usage_data()`, `chronicle_usage_to_json()` and `chronicle_usage_from_json()` build the report's data and read and write that file.
* `chronicle_sample_data()` now covers about six months, up from 30 days, and includes what the usage report needs: a `product_id` on every dataset (Connect moves between two product IDs part way through, as when a license is renewed), a content type (`app_mode`) on content hits, and raw Connect publish events and content snapshots for deployments. Sample content types now use Connect's `app_mode` values, such as `rmd-static` and `quarto-static`. Generating the sample takes a few seconds and about 10 MB.

# chronicle.reports 1.1.0

* chronicle.reports now requires R 4.2.0 or later.
* Added CSV download buttons to the Workbench Session Overview charts (Sessions Started Over Time and Startup Duration Over Time) and to the User Detail Session Timeline.
* The Connect and Workbench dashboards now show a notification listing any curated datasets that have no data, along with the path that was checked. `chronicle_data()` now returns `NULL` with a message when a curated dataset does not exist yet.
* The Connect and Workbench dashboards now declare that they require Posit Chronicle, so the Connect Gallery shows how to enable it when Chronicle is not running.
* The Connect and Workbench dashboards are now marked as admin-only in the Connect Gallery, which hides them from non-administrators.
* `chronicle_sample_data()` now also writes raw daily Workbench users data, and its sample Workbench user roles match the values Chronicle records.
* Fixed the Workbench User List Role filter, which showed no data for any role other than "All". The role choices now come from the data.
* Fixed user matching in the Connect and Workbench dashboards when more than one user GUID is associated with the same email address.

# chronicle.reports 1.0.0

* Added Workbench session reporting. These new reports require additional curated datasets: `workbench/session_start_totals`, `workbench/session_start_totals_by_user` and `workbench/session_duration` available in Workbench 2026.06.0 and later.
* Added CSV download buttons to the Connect and Workbench dashboards so users can export the data behind tables and charts.
* Published the `connect` and `workbench` apps as Posit Connect Gallery extensions for direct installation from the Connect Gallery.
* Added support for Posit Connect's AWS service-account OAuth integration.

## Breaking Changes

* The Connect Usage report now reads the new `connect/content_hits_totals` and `connect/content_hits_totals_by_user` datasets, and the previous visits-based content usage view has been removed. As a result, this version requires data from Chronicle running in Connect and Workbench versions 2026.06.0 and later. Pointing the dashboards at older Chronicle data will cause the affected reports to fail to load. If you wish to run the reports with older versions of chronicle, install version `0.2.2` using `pak::pak("posit-dev/chronicle-reports@v0.2.2")`
* Removed support for retrieving `"hourly"` raw metrics. `chronicle_raw_data()` and `chronicle_list_raw_data()` now only accept `frequency = "daily"`.

# chronicle.reports 0.2.2
* Added `CHRONICLE_DATA_WINDOW` environment variable to control the amount of data loaded on startup, significantly reducing startup time for large datasets in S3. When not set, all available data is loaded. Date range input changes automatically load additional data so all historical data remains accessible.
* Improved dashboard load times by deferring data loading until the user navigates to each tab. Datasets are only fetched when their corresponding tab is first visited.
* Fixed S3 data listing functions to correctly handle bucket paths with and without prefixes.

# chronicle.reports 0.2.1

* Improved Connect dashboard load time performance.
* Added optional `base_path` parameter to `chronicle_sample_data()` to allow writing sample data to a custom location.
* Aligned sample data structure with actual Chronicle data format.
* Simplified `chronicle_sample_data()` to generate only curated datasets (raw data generation removed).
* Fixed lintr warnings.

# chronicle.reports 0.2.0

* Significant refactor of the package structure and functions for improved maintainability.
* Add support for Curated Datasets (available in Chronicle 2026.1.0 and later).
* Introduced `chronicle_list_apps()` and `chronicle_run_app()` functions to manage and launch reporting apps.
* Introduced functions `chronicle_list_data()` and `chronicle_data()` to facilitate data retrieval from curated datasets.
* Introduced `chronicle_sample_data()` function to provide users with sample datasets for testing and exploration.
* Introduced `chronicle_list_raw_data()` and `chronicle_raw_data()` functions to facilitate data retrieval from raw datasets.
* Updated documentation to reflect changes in function names and usage.
* Miscellaneous dependency updates and bug fixes.

## Breaking Changes

* Removed deprecated `chr_get_metric_data()` and `chr_get_curated_metric_data()` functions. Use `chronicle_raw_data()` and `chronicle_data()` instead.
* Removed legacy apps: `connect_users`, `connect_user_totals`, and `workbench_users`. Use the newer `connect` and `workbench` apps instead.

# chronicle.reports 0.1.0

* Initial release of the `chronicle.reports` package.
* Provides two example reports that count named users in Connect and Workbench.
