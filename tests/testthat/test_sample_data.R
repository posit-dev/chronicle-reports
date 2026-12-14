# Tests for the package's sample data: its span, product IDs, content types and
# deployments. These use the exported function with its default, so they cover
# what users see. The sample is generated once for the whole file.

sample_path <- suppressMessages(
  chronicle_sample_data(
    base_path = withr::local_tempdir(.local_envir = testthat::teardown_env())
  )
)

collect_curated <- function(metric) {
  dplyr::collect(chronicle_data(metric, sample_path))
}

collect_raw <- function(metric) {
  dplyr::collect(chronicle_raw_data(metric, sample_path))
}

sample_today <- max(collect_curated("connect/user_totals")$date) + 1
sample_usage <- chronicle_usage_data(sample_path, today = sample_today)

test_that("the sample covers about six months of daily data", {
  hits <- collect_curated("connect/content_hits_totals_by_user")
  dates <- sort(unique(hits$date))

  expect_gte(length(dates), 170)
  expect_equal(max(dates), Sys.Date() - 1)
  expect_gte(length(unique(format(dates, "%Y-%m"))), 6)

  # the totals have a row for every day; hits can skip a quiet early weekend
  totals <- collect_curated("connect/user_totals")
  expect_equal(length(unique(totals$date)), 180)
})

test_that("every dataset has a populated product_id", {
  curated <- chronicle_list_data(sample_path)
  raw <- chronicle_list_raw_data(sample_path)

  for (metric in curated) {
    data <- collect_curated(metric)
    expect_true("product_id" %in% names(data), info = metric)
    expect_false(
      any(is.na(data$product_id) | data$product_id == ""),
      info = metric
    )
  }
  for (metric in raw) {
    data <- collect_raw(metric)
    expect_true("product_id" %in% names(data), info = metric)
    expect_false(
      any(is.na(data$product_id) | data$product_id == ""),
      info = metric
    )
  }
})

test_that("Connect moves between two product IDs and Workbench keeps one", {
  connect <- collect_curated("connect/user_totals")
  workbench <- collect_curated("workbench/user_totals")

  expect_equal(
    sort(unique(connect$product_id)),
    c("connect-license-a", "connect-license-b")
  )
  expect_equal(unique(workbench$product_id), "workbench-license")

  # one Connect product ID is in use on any day, and the second follows the first
  expect_equal(nrow(connect), length(unique(connect$date)))
  by_date <- connect[order(connect$date), ]
  expect_equal(
    rle(by_date$product_id)$values,
    c("connect-license-a", "connect-license-b")
  )
})

test_that("content hits carry a content type that matches the content list", {
  hits <- collect_curated("connect/content_hits_totals_by_user")
  totals <- collect_curated("connect/content_hits_totals")
  content <- collect_curated("connect/content_list")

  for (data in list(hits, totals)) {
    expect_false(any(is.na(data$app_mode) | data$app_mode == ""))
    expect_gte(length(unique(data$app_mode)), 4)
  }

  type_by_guid <- stats::setNames(content$type, content$id)
  expect_equal(hits$app_mode, unname(type_by_guid[hits$content_guid]))
  expect_true("shiny" %in% hits$app_mode)
  expect_true("quarto-static" %in% hits$app_mode)

  content_totals <- collect_curated("connect/content_totals")
  expect_true(all(content_totals$type %in% content$type))
})

test_that("the sample includes anonymous hits", {
  hits <- collect_curated("connect/content_hits_totals_by_user")
  expect_true(any(is.na(hits$user_guid)))
  expect_true(any(!is.na(hits$user_guid)))
})

test_that("the sample has deployments, including redeploys", {
  published <- collect_raw("connect_content_published")
  contents <- collect_raw("connect_contents")

  expect_gt(nrow(published), length(unique(published$content_guid)))
  expect_true(all(
    c("timestamp", "content_guid", "user_guid", "bundle_id") %in%
      names(published)
  ))
  expect_equal(anyDuplicated(published$bundle_id), 0L)

  # every deployed item has a type in a snapshot of its own license
  described <- unique(paste(contents$product_id, contents$guid))
  expect_true(all(
    paste(published$product_id, published$content_guid) %in% described
  ))
  expect_false(any(is.na(contents$app_mode) | contents$app_mode == ""))
})

test_that("content last_deployed_time agrees with the deployment events", {
  published <- collect_raw("connect_content_published")
  content <- collect_curated("connect/content_list")

  latest <- tapply(
    as.numeric(as.Date(published$timestamp)),
    published$content_guid,
    max
  )
  listed <- stats::setNames(
    as.numeric(as.Date(content$last_deployed_time)),
    content$id
  )

  expect_equal(unname(listed[names(latest)]), as.vector(latest))
})

test_that("activity grows over the period", {
  users <- sample_usage$active_users

  for (product in c("connect", "workbench")) {
    by_month <- tapply(
      users$users[users$product == product],
      users$month[users$product == product],
      max
    )
    expect_lt(by_month[[1]], by_month[[length(by_month) - 1]], label = product)
  }
})

test_that("the usage report has data in every table across several months", {
  tables <- sample_usage

  for (name in setdiff(names(tables), "servers")) {
    expect_gte(length(unique(tables[[name]]$month)), 6, label = name)
  }
  # servers are daily, with no month column
  expect_gte(length(unique(tables$servers$date)), 180)
  expect_equal(
    sort(unique(tables$content_hits$product_id)),
    c("connect-license-a", "connect-license-b")
  )
  expect_equal(unique(tables$sessions$product_id), "workbench-license")
  expect_true(all(c(TRUE, FALSE) %in% tables$content_hits$authenticated))
  expect_gte(length(unique(tables$sessions$session_type)), 3)

  deployments <- tables$content_deployments
  expect_false("unknown" %in% deployments$app_mode)
  expect_true(any(deployments$deployments > deployments$unique_content))
})

test_that("a short span is still available for fast tests", {
  path <- create_sample_chronicle_data()
  on.exit(unlink(path, recursive = TRUE))

  hits <- dplyr::collect(chronicle_data(
    "connect/content_hits_totals_by_user",
    path
  ))
  expect_equal(length(unique(hits$date)), 30)
  expect_true("product_id" %in% names(hits))
})

test_that("a complete sample includes publish events and both heartbeat datasets", {
  path <- withr::local_tempdir()
  dir.create(file.path(path, "curated", "v2", "connect"), recursive = TRUE)
  for (product in c("connect", "workbench")) {
    dir.create(
      file.path(path, "curated", "v2", product, "heartbeats"),
      recursive = TRUE
    )
  }
  expect_false(validate_sample_data_structure(path))

  dir.create(
    file.path(path, "daily", "v2", "connect_content_published"),
    recursive = TRUE
  )
  expect_true(validate_sample_data_structure(path))
})

test_that("opening an older custom sample preserves its contents", {
  path <- withr::local_tempdir()
  dir.create(file.path(path, "curated", "v2", "connect"), recursive = TRUE)
  dir.create(
    file.path(path, "daily", "v2", "connect_content_published"),
    recursive = TRUE
  )
  saved <- file.path(path, "my-report.json")
  writeLines("{}", saved)
  expect_error(chronicle_sample_data(base_path = path), "empty directory")
  expect_identical(readLines(saved), "{}")
  expect_true(dir.exists(file.path(
    path,
    "daily",
    "v2",
    "connect_content_published"
  )))
})

test_that("custom samples remain separate from the session's default sample", {
  expect_identical(chronicle_sample_data(base_path = sample_path), sample_path)
  expect_identical(
    chronicle_sample_data(),
    file.path(tempdir(), "chronicle-sample-data")
  )
})

test_that("the sample has heartbeats for both products", {
  for (product in c("connect", "workbench")) {
    beats <- collect_curated(paste0(product, "/heartbeats"))

    expect_setequal(
      names(beats),
      c("date", "timestamp", "host_name", "product_id", "environment")
    )
    expect_gt(nrow(beats), 0)
    expect_false(any(is.na(beats$host_name) | beats$host_name == ""))
    # Workbench has four days without any heartbeat
    expect_equal(
      length(unique(beats$date)),
      if (product == "workbench") 176 else 180
    )
  }
})

test_that("the sample Workbench servers have a four-day outage", {
  servers <- sample_usage$servers
  s <- servers[servers$product == "workbench", ]
  last_day <- s[s$date == max(s$date), ]
  current <- s[s$product_id == last_day$product_id[last_day$servers_max > 0], ]

  # The days without a heartbeat are zero-filled. The last beat before the gap
  # still covers the first window of its first day.
  down <- current[current$servers_max == 0, ]
  expect_equal(nrow(down), 3L)
  expect_equal(as.numeric(diff(range(down$date))), 2)
  beats <- collect_curated("workbench/heartbeats")
  gap <- seq(min(down$date) - 1, by = "day", length.out = 4)
  expect_false(any(gap %in% beats$date))
  expect_equal(
    current$servers_min[current$date %in% gap],
    rep(0, 4)
  )
})

test_that("the sample servers show an outage, an extra host and a churn day", {
  servers <- sample_usage$servers

  expect_gt(nrow(servers), 0)
  for (p in c("connect", "workbench")) {
    s <- servers[servers$product == p, ]
    # the outage is on a day of the license in use at the end of the sample:
    # the only product ID with a server running on the last day
    last_day <- s[s$date == max(s$date), ]
    current_id <- last_day$product_id[last_day$servers_max > 0]
    expect_length(current_id, 1)
    current <- s[s$product_id == current_id, ]
    expect_true(
      any(current$servers_min == 0 & current$servers_max > 0),
      label = p
    )
    expect_true(any(s$servers_max > stats::median(s$servers_median)), label = p)
  }
})

test_that("long-sample Connect user totals follow the viewer ramp", {
  totals <- sample_connect_user_totals_internal(SAMPLE_DAYS)

  expect_lt(totals$named_users[1], totals$named_users[nrow(totals)])
  expect_equal(
    totals$named_users,
    totals$administrators + totals$publishers + totals$viewers
  )
  expect_equal(totals$named_users[nrow(totals)], 26L)
  expect_true(all(diff(totals$viewers) >= 0))
})
