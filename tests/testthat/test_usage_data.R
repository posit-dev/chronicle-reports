usage_fixture_tables <- function() {
  path <- create_usage_fixture()
  withr::defer(unlink(path, recursive = TRUE), envir = parent.frame())
  chronicle_usage_data(path, months = 12, today = USAGE_TEST_TODAY)
}

month_of <- function(x) as.Date(paste0(x, "-01"))

test_that("returns the five tables with the documented columns", {
  tables <- usage_fixture_tables()

  expect_named(
    tables,
    c(
      "active_users",
      "content_hits",
      "content_deployments",
      "sessions",
      "servers"
    )
  )
  expect_named(
    tables$active_users,
    c("month", "product", "product_id", "users")
  )
  expect_named(
    tables$content_hits,
    c("month", "product_id", "app_mode", "authenticated", "hits")
  )
  expect_named(
    tables$content_deployments,
    c("month", "product_id", "app_mode", "deployments", "unique_content")
  )
  expect_named(
    tables$sessions,
    c("month", "product_id", "session_type", "sessions")
  )
  expect_named(
    tables$servers,
    c(
      "date",
      "product",
      "product_id",
      "servers_min",
      "servers_max",
      "servers_median"
    )
  )
})

test_that("Connect active users are distinct per month and exclude anonymous", {
  au <- usage_fixture_tables()$active_users
  connect <- au[au$product == "connect", ]

  oct <- connect[
    connect$month == month_of("2026-10") & connect$product_id == "p1",
  ]
  expect_equal(oct$users, 2L) # u1 on two days counts once; NA and "" excluded

  nov <- connect[connect$month == month_of("2026-11"), ]
  expect_equal(nov$users[nov$product_id == "p1"], 1L)
  expect_equal(nov$users[nov$product_id == "p2"], 1L)
})

test_that("Workbench active users are distinct per month", {
  au <- usage_fixture_tables()$active_users
  wb <- au[au$product == "workbench", ]

  expect_equal(wb$users[wb$month == month_of("2026-10")], 2L)
  expect_equal(wb$users[wb$month == month_of("2026-11")], 1L)
})

test_that("content hits split authenticated from anonymous by app_mode", {
  hits <- usage_fixture_tables()$content_hits
  oct <- hits[hits$month == month_of("2026-10") & hits$product_id == "p1", ]

  get <- function(mode, auth) {
    oct$hits[oct$app_mode == mode & oct$authenticated == auth]
  }
  expect_equal(get("shiny", TRUE), 7L)
  expect_equal(get("shiny", FALSE), 4L) # NA user_guid
  expect_equal(get("quarto-static", TRUE), 3L)
  expect_equal(get("quarto-static", FALSE), 1L) # empty-string user_guid
})

test_that("deployments count redeploys, unique content counts each item once", {
  dep <- usage_fixture_tables()$content_deployments
  oct <- dep[dep$month == month_of("2026-10"), ]

  shiny <- oct[oct$app_mode == "shiny", ]
  expect_equal(shiny$deployments, 3L) # c1 deployed 3 times
  expect_equal(shiny$unique_content, 1L)

  # c2 moved to quarto-static in the latest snapshot
  quarto <- oct[oct$app_mode == "quarto-static", ]
  expect_equal(quarto$deployments, 1L)
  expect_equal(quarto$unique_content, 1L)
})

test_that("content missing from the snapshots has an unknown app_mode", {
  dep <- usage_fixture_tables()$content_deployments
  nov <- dep[dep$month == month_of("2026-11"), ]
  expect_equal(nov$app_mode, "unknown")
  expect_equal(nov$deployments, 1L)
})

test_that("sessions are grouped by IDE", {
  s <- usage_fixture_tables()$sessions
  oct <- s[s$month == month_of("2026-10"), ]

  expect_equal(oct$sessions[oct$session_type == "RStudio"], 3L)
  expect_equal(oct$sessions[oct$session_type == "Positron"], 2L)
})

test_that("data outside the 12-month window is excluded", {
  tables <- usage_fixture_tables()
  first_month <- month_of("2025-12")

  for (tbl in tables[names(tables) != "servers"]) {
    expect_true(all(tbl$month >= first_month))
    expect_true(all(tbl$month <= month_of("2026-11")))
  }
  hits <- tables$content_hits
  expect_false(any(hits$hits == 100L))
})

test_that("an empty product_id is labelled rather than dropped", {
  path <- create_usage_fixture()
  on.exit(unlink(path, recursive = TRUE))
  hits <- data.frame(
    date = as.Date("2026-10-10"),
    product_id = "",
    environment = "prod",
    content_guid = "c1",
    user_guid = "u1",
    hits = 3L,
    app_mode = "shiny"
  )
  unlink(
    file.path(path, "curated/v2/connect/content_hits_totals_by_user"),
    recursive = TRUE
  )
  write_sample_parquet_internal(
    hits,
    path,
    "connect/content_hits_totals_by_user"
  )

  tables <- chronicle_usage_data(path, today = USAGE_TEST_TODAY)
  expect_equal(
    unique(tables$content_hits$product_id),
    USAGE_UNSPECIFIED_PRODUCT
  )
})

test_that("missing datasets give empty tables with the right columns", {
  empty <- withr::local_tempdir()
  expect_message(
    tables <- chronicle_usage_data(empty, today = USAGE_TEST_TODAY),
    "not found"
  )
  for (tbl in tables) {
    expect_equal(nrow(tbl), 0L)
  }
  expect_named(
    tables$content_hits,
    c("month", "product_id", "app_mode", "authenticated", "hits")
  )
  expect_s3_class(tables$servers$date, "Date")
})

test_that("servers has both products and numeric columns", {
  servers <- usage_fixture_tables()$servers
  expect_setequal(servers$product, c("connect", "workbench"))
  expect_false("host_name" %in% names(servers))
  for (col in c("servers_min", "servers_max", "servers_median")) {
    expect_type(servers[[col]], "double")
  }
})

test_that("servers excludes the as-of day and rows before the window", {
  servers <- usage_fixture_tables()$servers
  expect_true(all(servers$date >= as.Date("2025-12-01")))
  expect_true(all(servers$date < USAGE_TEST_TODAY))
  expect_equal(max(servers$date), USAGE_TEST_TODAY - 1)
})

test_that("servers values for the fixture", {
  servers <- usage_fixture_tables()$servers
  day <- servers[
    servers$product == "connect" &
      servers$product_id == "p1" &
      servers$date == as.Date("2026-10-03"),
  ]
  expect_equal(nrow(day), 1L)
  expect_equal(day$servers_max, 2)
})

test_that("a missing heartbeat dataset gives an empty servers table", {
  path <- create_usage_fixture()
  on.exit(unlink(path, recursive = TRUE))
  unlink(file.path(path, "curated/v2/connect/heartbeats"), recursive = TRUE)
  unlink(file.path(path, "curated/v2/workbench/heartbeats"), recursive = TRUE)
  tables <- chronicle_usage_data(path, today = USAGE_TEST_TODAY)
  expect_equal(nrow(tables$servers), 0L)
  expect_equal(names(tables$servers), names(usage_empty_tables()$servers))
})

test_that("an existing heartbeat dataset with no rows in the window is empty", {
  path <- create_usage_fixture()
  on.exit(unlink(path, recursive = TRUE))
  for (metric in c("connect/heartbeats", "workbench/heartbeats")) {
    unlink(file.path(path, "curated/v2", metric), recursive = TRUE)
    write_usage_heartbeats(
      data.frame(
        timestamp = as.POSIXct("2024-01-01 12:00:00", tz = "UTC"),
        host_name = "h1",
        product_id = "p1"
      ),
      path,
      metric
    )
  }
  tables <- chronicle_usage_data(path, today = USAGE_TEST_TODAY)
  expect_equal(nrow(tables$servers), 0L)
  expect_identical(
    vapply(tables$servers, function(x) class(x)[1], ""),
    vapply(usage_empty_tables()$servers, function(x) class(x)[1], "")
  )
})

test_that("heartbeats without product_id are labelled (unspecified)", {
  path <- create_usage_fixture()
  on.exit(unlink(path, recursive = TRUE))
  unlink(file.path(path, "curated/v2/connect/heartbeats"), recursive = TRUE)
  beats <- data.frame(
    timestamp = as.POSIXct("2026-10-10 12:00:00", tz = "UTC"),
    host_name = "h1"
  )
  write_usage_heartbeats(beats, path, "connect/heartbeats")
  tables <- chronicle_usage_data(path, today = USAGE_TEST_TODAY)
  connect <- tables$servers[tables$servers$product == "connect", ]
  expect_equal(unique(connect$product_id), USAGE_UNSPECIFIED_PRODUCT)
})

test_that("servers has no zero row for days the heartbeats do not reach", {
  path <- create_usage_fixture()
  on.exit(unlink(path, recursive = TRUE))
  unlink(file.path(path, "curated/v2/connect/heartbeats"), recursive = TRUE)
  # The heartbeats end a day before the last reported day (today - 1)
  write_usage_heartbeats(
    data.frame(
      timestamp = as.POSIXct("2026-11-03 00:00:00", tz = "UTC") +
        300 * 0:(2 * 288 - 1),
      host_name = "h1",
      product_id = "p1"
    ),
    path,
    "connect/heartbeats"
  )
  tables <- chronicle_usage_data(path, today = USAGE_TEST_TODAY)
  connect <- tables$servers[tables$servers$product == "connect", ]
  expect_equal(connect$date, as.Date(c("2026-11-03", "2026-11-04")))
  expect_equal(connect$servers_min, c(1, 1))
})

test_that("an empty dataset directory counts as missing", {
  path <- create_usage_fixture()
  on.exit(unlink(path, recursive = TRUE))
  dir <- file.path(path, "curated/v2/workbench/session_start_totals_by_user")
  unlink(dir, recursive = TRUE)
  dir.create(dir, recursive = TRUE)

  tables <- suppressMessages(chronicle_usage_data(path, today = USAGE_TEST_TODAY))
  expect_equal(nrow(tables$sessions), 0L)
  expect_false(any(tables$active_users$product == "workbench"))
  expect_gt(nrow(tables$content_hits), 0L)
})

test_that("an empty daily dataset directory counts as missing", {
  path <- create_usage_fixture()
  on.exit(unlink(path, recursive = TRUE))
  dir <- file.path(path, "daily/v2/connect_contents")
  unlink(dir, recursive = TRUE)
  dir.create(dir, recursive = TRUE)

  expect_message(
    tables <- chronicle_usage_data(path, today = USAGE_TEST_TODAY),
    "'connect_contents' has no data"
  )
  deployments <- tables$content_deployments
  expect_gt(nrow(deployments), 0L)
  expect_true(all(deployments$app_mode == "unknown"))
})

test_that("files in partitions before the window are not read", {
  # The window starts 2025-12-01. These files are not Parquet, so reading
  # either one would fail.
  corrupt <- c(
    "curated/v2/connect/content_hits_totals_by_user/date=2025-01-01/part-0.parquet",
    "daily/v2/connect_contents/2024/06/01/data.parquet"
  )
  for (file in corrupt) {
    path <- create_usage_fixture()
    expected <- chronicle_usage_data(path, today = USAGE_TEST_TODAY)
    dir.create(dirname(file.path(path, file)), recursive = TRUE)
    writeLines("not a parquet file", file.path(path, file))

    expect_equal(
      chronicle_usage_data(path, today = USAGE_TEST_TODAY),
      expected,
      label = file
    )
    unlink(path, recursive = TRUE)
  }
})

test_that("a column that older files lack keeps its values in newer files", {
  path <- withr::local_tempdir()
  # The oldest file sorts first and was written before product_id and
  # app_mode existed
  old <- data.frame(
    date = as.Date("2026-01-05"),
    environment = "prod",
    content_guid = "c1",
    user_guid = "u1",
    hits = 3L
  )
  new <- data.frame(
    date = as.Date("2026-10-05"),
    product_id = "p1",
    environment = "prod",
    content_guid = "c1",
    user_guid = "u2",
    hits = 5L,
    app_mode = "shiny"
  )
  write_sample_parquet_internal(old, path, "connect/content_hits_totals_by_user")
  write_sample_parquet_internal(new, path, "connect/content_hits_totals_by_user")

  tables <- suppressMessages(
    chronicle_usage_data(path, today = USAGE_TEST_TODAY)
  )
  hits <- tables$content_hits
  expect_equal(nrow(hits), 2L)
  expect_equal(hits$month, month_of(c("2026-01", "2026-10")))
  expect_equal(hits$product_id, c(USAGE_UNSPECIFIED_PRODUCT, "p1"))
  expect_equal(hits$app_mode, c("unknown", "shiny"))
  expect_equal(hits$hits, c(3, 5))
})

test_that("daily timestamps in nanoseconds keep their month", {
  # Chronicle writes daily timestamps as Timestamp(Nanosecond), often with
  # digits below a microsecond. DuckDB's cast to TIMESTAMPTZ rounds them to
  # the nearest microsecond.
  path <- withr::local_tempdir()
  write_ns <- function(metric, day, timestamps, ...) {
    table <- arrow::arrow_table(
      timestamp = arrow::Array$create(timestamps)$cast(
        arrow::timestamp("ns", "UTC")
      ),
      product_id = "p1",
      ...
    )
    file <- file.path(path, "daily/v2", metric, day, "data.parquet")
    dir.create(dirname(file), recursive = TRUE)
    arrow::write_parquet(table, file)
  }
  write_ns(
    "connect_content_published",
    "2026/10/31",
    "2026-10-31T23:59:59.123456789Z",
    content_guid = "c1"
  )
  write_ns(
    "connect_content_published",
    "2026/11/01",
    "2026-11-01T00:00:00.000000500Z",
    content_guid = "c2"
  )
  write_ns(
    "connect_contents",
    "2026/11/02",
    rep("2026-11-02T08:00:00.123456789Z", 2),
    guid = c("c1", "c2"),
    app_mode = c("shiny", "quarto-static")
  )

  tables <- suppressMessages(
    chronicle_usage_data(path, today = USAGE_TEST_TODAY)
  )
  deployments <- tables$content_deployments
  expect_equal(deployments$month, month_of(c("2026-10", "2026-11")))
  expect_equal(deployments$product_id, c("p1", "p1"))
  expect_equal(deployments$app_mode, c("shiny", "quarto-static"))
  expect_equal(deployments$deployments, c(1, 1))
})
