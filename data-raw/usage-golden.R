# Builds the golden cases under inst/usage/testdata/.
#
# Each case holds `case.json` (the `today` and `months` the report is built
# for), `data/` (a small Chronicle base path) and `expected.json` (the output of
# `chronicle_usage_to_json()` for that data).
#
# The expected files lock in the numbers of the implementation that existed
# when they were written. Only regenerate them when a change to the numbers is
# intended, never to make a failing test pass.
#
# Run from the repository root: Rscript data-raw/usage-golden.R

devtools::load_all(quiet = TRUE)
source("tests/testthat/helper-usage-data.R")

root <- file.path("inst", "usage", "testdata")
unlink(root, recursive = TRUE)
dir.create(root, recursive = TRUE)

ts <- function(x) as.POSIXct(x, tz = "UTC")

add_case <- function(name, today, build) {
  case <- file.path(root, name)
  data_dir <- file.path(case, "data")
  dir.create(data_dir, recursive = TRUE)
  build(data_dir)

  jsonlite::write_json(
    list(today = today, months = 12L),
    file.path(case, "case.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )
  tables <- suppressMessages(
    chronicle_usage_data(data_dir, months = 12, today = as.Date(today))
  )
  chronicle_usage_to_json(tables, file.path(case, "expected.json"))
}

add_case("report_window", "2026-11-06", function(dir) create_usage_fixture(dir))
add_case("month_end", "2026-10-31", function(dir) create_usage_fixture(dir))

add_case("unspecified_product", "2026-11-06", function(dir) {
  create_usage_fixture(dir)

  # Hits with a missing or empty product, and missing or empty app_mode
  hits <- data.frame(
    date = as.Date("2026-10-10"),
    product_id = c("", NA, "p1", "p1", ""),
    environment = "prod",
    content_guid = c("u-a", "u-b", "u-c", "u-d", "u-e"),
    user_guid = c("x1", "x2", "x3", NA, ""),
    hits = c(3L, 4L, 5L, 6L, 7L),
    app_mode = c("shiny", "shiny", NA, "", "shiny"),
    stringsAsFactors = FALSE
  )
  write_sample_parquet_internal(
    hits, dir, "connect/content_hits_totals_by_user"
  )

  # A session with a missing and an empty product, and an empty session type
  sessions <- data.frame(
    date = as.Date("2026-10-11"),
    product_id = c("", NA, "p1"),
    environment = "prod",
    user_guid = c("w7", "w8", "w9"),
    session_type = c("RStudio", "RStudio", ""),
    sessions_started = c(2L, 3L, 4L),
    stringsAsFactors = FALSE
  )
  write_sample_parquet_internal(
    sessions, dir, "workbench/session_start_totals_by_user"
  )

  # Content published with the same product_id as its snapshot, so NA must
  # join to NA and "" to "". The snapshots carry a real app_mode.
  published <- data.frame(
    timestamp = ts(c("2026-10-12 10:00:00", "2026-10-12 11:00:00")),
    product_id = c(NA, ""),
    content_guid = c("n1", "e1"),
    user_guid = "u1",
    bundle_id = c("11", "12"),
    stringsAsFactors = FALSE
  )
  write_usage_raw(published, dir, "connect_content_published")

  contents <- data.frame(
    timestamp = ts(c("2026-10-13 08:00:00", "2026-10-13 08:00:00")),
    product_id = c(NA, ""),
    guid = c("n1", "e1"),
    app_mode = c("quarto-static", "python-shiny"),
    stringsAsFactors = FALSE
  )
  write_usage_raw(contents, dir, "connect_contents")
})

add_case("old_columns", "2026-11-06", function(dir) {
  create_usage_fixture(dir)
  unlink(file.path(dir, "curated"), recursive = TRUE)

  hits <- data.frame(
    date = as.Date(c("2026-10-03", "2026-10-03", "2026-10-20", "2026-11-02")),
    environment = "prod",
    content_guid = c("c1", "c1", "c2", "c1"),
    user_guid = c("u1", NA, "u1", "u2"),
    hits = c(5L, 4L, 3L, 1L),
    stringsAsFactors = FALSE
  )
  write_sample_parquet_internal(
    hits, dir, "connect/content_hits_totals_by_user"
  )

  sessions <- data.frame(
    date = as.Date(c("2026-10-03", "2026-10-04", "2026-11-01")),
    environment = "prod",
    user_guid = c("w1", "w2", "w1"),
    session_type = c("RStudio", "Positron", "RStudio"),
    sessions_started = c(2L, 1L, 4L),
    stringsAsFactors = FALSE
  )
  write_sample_parquet_internal(
    sessions, dir, "workbench/session_start_totals_by_user"
  )
})

add_case("connect_only", "2026-11-06", function(dir) {
  create_usage_fixture(dir)
  unlink(file.path(dir, "daily"), recursive = TRUE)
  unlink(
    file.path(dir, "curated", "v2", "workbench"),
    recursive = TRUE
  )
})

add_case("timezone_boundary", "2026-11-06", function(dir) {
  hits <- data.frame(
    date = as.Date("2026-10-31"),
    product_id = "p1",
    environment = "prod",
    content_guid = "c1",
    user_guid = "u1",
    hits = 2L,
    app_mode = "shiny",
    stringsAsFactors = FALSE
  )
  write_sample_parquet_internal(
    hits, dir, "connect/content_hits_totals_by_user"
  )

  published <- data.frame(
    timestamp = ts(c("2026-10-31 23:30:00", "2026-11-01 00:30:00")),
    product_id = "p1",
    content_guid = c("c1", "c2"),
    user_guid = "u1",
    bundle_id = c("1", "2"),
    stringsAsFactors = FALSE
  )
  write_usage_raw(published, dir, "connect_content_published")

  contents <- data.frame(
    timestamp = ts(c("2026-11-02 08:00:00", "2026-11-02 08:00:00")),
    product_id = "p1",
    guid = c("c1", "c2"),
    app_mode = c("shiny", "quarto-static"),
    stringsAsFactors = FALSE
  )
  write_usage_raw(contents, dir, "connect_contents")
})

add_case("empty", "2026-11-06", function(dir) {
  writeLines("Intentionally has no Chronicle data.", file.path(dir, "README"))
})
