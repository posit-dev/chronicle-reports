usage_fixture_tables <- function() {
  path <- create_usage_fixture()
  withr::defer(unlink(path, recursive = TRUE), envir = parent.frame())
  chronicle_usage_data(path, months = 12, today = USAGE_TEST_TODAY)
}

month_of <- function(x) as.Date(paste0(x, "-01"))

test_that("the default as-of date follows UTC in either local timezone", {
  path <- withr::local_tempdir()
  for (zone in c("Pacific/Kiritimati", "Etc/GMT+12")) {
    withr::with_timezone(zone, {
      before <- as.Date(Sys.time(), tz = "UTC")
      tables <- suppressMessages(chronicle_usage_data(path))
      expect_true(
        attr(tables, "as_of") %in% c(before, as.Date(Sys.time(), tz = "UTC"))
      )
    })
  }
})

test_that("monthly counts and content snapshots stop at the as-of day", {
  path <- create_usage_fixture(withr::local_tempdir())
  tables <- chronicle_usage_data(path, today = as.Date("2026-10-03"))
  expect_equal(sum(tables$content_hits$hits), 11)
  expect_equal(sum(tables$sessions$sessions), 3)
  expect_equal(nrow(tables$content_deployments), 0)

  published <- chronicle_usage_data(
    path,
    today = as.Date("2026-10-05")
  )$content_deployments
  expect_equal(published$deployments, 3)
  expect_equal(published$app_mode, "shiny")
})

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

test_that("legacy partitions preserve newer monthly usage fields", {
  path <- create_usage_fixture(withr::local_tempdir())
  expected <- chronicle_usage_data(path, today = USAGE_TEST_TODAY)
  for (metric in c(
    "connect/content_hits_totals_by_user",
    "workbench/session_start_totals_by_user"
  )) {
    legacy <- dplyr::collect(chronicle_data(metric, path))[1, ]
    legacy$product_id <- NULL
    legacy$app_mode <- NULL
    legacy$date <- as.Date("2020-01-01")
    write_sample_parquet_internal(legacy, path, metric)
  }
  for (metric in c("connect_content_published", "connect_contents")) {
    legacy <- dplyr::collect(chronicle_raw_data(metric, path))[1, ]
    legacy <- dplyr::select(
      legacy,
      -dplyr::any_of(c("product_id", "app_mode", "Year", "Month", "Day"))
    )
    legacy$timestamp <- as.POSIXct("2020-01-01", tz = "UTC")
    write_usage_raw(legacy, path, metric)
  }
  expect_equal(chronicle_usage_data(path, today = USAGE_TEST_TODAY), expected)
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

test_that("usage is empty before the first date partitions are created", {
  path <- withr::local_tempdir()
  dir.create(file.path(path, "curated/v2/connect/heartbeats"), recursive = TRUE)
  published <- file.path(path, "daily/v2/connect_content_published")
  dir.create(published, recursive = TRUE)

  tables <- suppressMessages(chronicle_usage_data(path))
  expect_true(all(vapply(tables, nrow, integer(1)) == 0))
})

test_that("retention can leave empty partition directories alongside usable data", {
  path <- create_usage_fixture(withr::local_tempdir())
  files <- list.files(
    path,
    pattern = "\\.parquet$",
    recursive = TRUE,
    full.names = TRUE
  )
  workbench_beats <- files[grepl("/workbench/heartbeats/", files, fixed = TRUE)]
  snapshots <- files[grepl("/connect_contents/", files, fixed = TRUE)]
  unlink(c(workbench_beats, snapshots))

  read_usage <- function() {
    suppressMessages(chronicle_usage_data(path, today = USAGE_TEST_TODAY))
  }
  tables <- read_usage()
  expect_identical(unique(tables$servers$product), "connect")
  expect_gt(sum(tables$content_hits$hits), 0)
  expect_identical(unique(tables$content_deployments$app_mode), "unknown")

  unlink(files)
  expect_true(all(vapply(read_usage(), nrow, integer(1)) == 0))
  writeLines("corrupt", workbench_beats[1])
  expect_error(read_usage(), "[Pp]arquet")
})

test_that("an inaccessible product directory stops a partial usage report", {
  skip_on_os("windows")
  path <- create_usage_fixture(withr::local_tempdir())
  workbench <- file.path(path, "curated/v2/workbench")
  withr::defer(Sys.chmod(workbench, "0700"))
  Sys.chmod(workbench, "0000")
  skip_if(file.access(workbench, 1L) == 0L, "Directory remains accessible")
  expect_error(
    chronicle_usage_data(path, today = USAGE_TEST_TODAY),
    "workbench"
  )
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
