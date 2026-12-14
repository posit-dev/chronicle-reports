test_that("chronicle_data loads curated data successfully", {
  # Create sample data
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))

  # Load Connect user totals
  data <- chronicle_data("connect/user_totals", base_path)

  # Check that we get an Arrow dataset
  expect_s3_class(data, "FileSystemDataset")

  # Check that we can collect data
  collected <- dplyr::collect(data)
  expect_s3_class(collected, "data.frame")

  # Check expected columns
  expect_true("date" %in% names(collected))
  expect_true("named_users" %in% names(collected))
  expect_true("active_users_1day" %in% names(collected))
  expect_true("publishers" %in% names(collected))

  # Check expected number of rows (30 days of data)
  expect_equal(nrow(collected), 30)

  # Check data types
  expect_s3_class(collected$date, "Date")
  expect_type(collected$named_users, "integer")
})

test_that("chronicle_data works with different metrics", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))

  # Test Connect user list
  data <- chronicle_data("connect/user_list", base_path)
  collected <- dplyr::collect(data)
  expect_true("username" %in% names(collected))
  expect_true("email" %in% names(collected))
  expect_equal(nrow(collected), 26) # 26 sample users

  # Test Workbench user totals
  data <- chronicle_data("workbench/user_totals", base_path)
  collected <- dplyr::collect(data)
  expect_true("administrators" %in% names(collected))
  expect_true("super_administrators" %in% names(collected))
  expect_equal(nrow(collected), 30) # 30 days

  # Test Workbench user list
  data <- chronicle_data("workbench/user_list", base_path)
  collected <- dplyr::collect(data)
  expect_true("username" %in% names(collected))
  expect_equal(nrow(collected), 21) # 21 sample users
})

test_that("chronicle_data loads workbench session start totals", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))

  data <- chronicle_data("workbench/session_start_totals", base_path)
  collected <- dplyr::collect(data)

  # Expected columns
  expect_true(all(
    c(
      "environment",
      "session_type",
      "sessions_started",
      "median_startup_duration_ms",
      "p95_startup_duration_ms",
      "date"
    ) %in%
      names(collected)
  ))

  # Data types and sanity checks
  expect_s3_class(collected$date, "Date")
  expect_type(collected$sessions_started, "integer")
  # Groups only exist where sessions occurred (derived from session-level rows)
  expect_true(all(collected$sessions_started >= 1))
  # p95 should be >= median for every group
  expect_true(all(
    collected$p95_startup_duration_ms >= collected$median_startup_duration_ms
  ))
  # At most one row per (environment, session type) per day over 30 days
  expect_gt(nrow(collected), 0)
  expect_lte(nrow(collected), 30 * 3 * 4)
})

test_that("chronicle_data loads workbench session start totals by user", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))

  data <- chronicle_data(
    "workbench/session_start_totals_by_user",
    base_path
  )
  collected <- dplyr::collect(data)

  # Expected columns (includes user_guid)
  expect_true(all(
    c(
      "environment",
      "user_guid",
      "session_type",
      "sessions_started",
      "median_startup_duration_ms",
      "p95_startup_duration_ms",
      "date"
    ) %in%
      names(collected)
  ))

  expect_s3_class(collected$date, "Date")
  expect_type(collected$sessions_started, "integer")
  expect_true(all(collected$sessions_started >= 1))
  expect_true(all(
    collected$p95_startup_duration_ms >= collected$median_startup_duration_ms
  ))
  # With a single session, p95 must equal median.
  single_session <- collected[collected$sessions_started == 1L, ]
  if (nrow(single_session) > 0) {
    expect_equal(
      single_session$p95_startup_duration_ms,
      single_session$median_startup_duration_ms
    )
  }
  # 12 sample users
  expect_equal(length(unique(collected$user_guid)), 12)
})

test_that("chronicle_data loads workbench session duration", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))

  data <- chronicle_data("workbench/session_duration", base_path)
  collected <- dplyr::collect(data)

  # Expected columns (session-level rows)
  expect_true(all(
    c(
      "host_name",
      "environment",
      "user_guid",
      "session_type",
      "session_id",
      "duration_seconds",
      "session_started_at",
      "session_ended_at",
      "exit_code",
      "exit_reason",
      "date"
    ) %in%
      names(collected)
  ))

  # Data types and sanity checks
  expect_s3_class(collected$date, "Date")
  expect_type(collected$duration_seconds, "integer")
  expect_true(all(collected$duration_seconds > 0))
  expect_s3_class(collected$session_started_at, "POSIXct")
  expect_s3_class(collected$session_ended_at, "POSIXct")
  # Ended-at must always follow started-at by exactly the duration.
  expect_equal(
    as.numeric(
      collected$session_ended_at - collected$session_started_at,
      units = "secs"
    ),
    as.numeric(collected$duration_seconds)
  )
  # Exit reasons drawn from the expected set
  expect_true(all(
    collected$exit_reason %in%
      c(
        "NormalExit",
        "Killed",
        "Crashed",
        "MemoryLimitExceeded",
        "TooManyOpenFiles",
        "NotEnoughMemory",
        "Unknown"
      )
  ))
  # 12 sample users, matching the by-user dataset
  expect_equal(length(unique(collected$user_guid)), 12)

  # Every session user resolves to a username via the user list (the apps
  # join user_guid -> user_list$id for display).
  user_list <- chronicle_data("workbench/user_list", base_path) |>
    dplyr::collect()
  expect_true(all(collected$user_guid %in% user_list$id))

  # All three session datasets are derived from the same master sessions. Every
  # STARTED session is counted in the startup totals, while session_duration
  # holds only the sessions that have ENDED, so the started totals must be at
  # least the session_duration row count -- and strictly greater, because some
  # sessions are always still running (not all started sessions have ended).
  totals <- chronicle_data("workbench/session_start_totals", base_path) |>
    dplyr::collect()
  expect_gt(sum(totals$sessions_started), nrow(collected))

  by_user <- chronicle_data(
    "workbench/session_start_totals_by_user",
    base_path
  ) |>
    dplyr::collect()
  expect_gt(sum(by_user$sessions_started), nrow(collected))

  # Per-user, per-type started counts are always >= the ended (duration) counts.
  duration_counts <- table(collected$user_guid, collected$session_type)
  for (u in rownames(duration_counts)) {
    for (st in colnames(duration_counts)) {
      expect_gte(
        sum(by_user$sessions_started[
          by_user$user_guid == u & by_user$session_type == st
        ]),
        as.integer(duration_counts[u, st])
      )
    }
  }
})

test_that("chronicle_data supports date filtering", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))

  # Load and filter by date
  data <- chronicle_data("connect/user_totals", base_path)
  collected <- dplyr::collect(data)

  # Filter to first date (dynamically)
  first_date <- min(collected$date)
  filtered <- data |>
    dplyr::filter(date == first_date) |>
    dplyr::collect()

  expect_equal(nrow(filtered), 1)
  expect_equal(filtered$date, first_date)
  expect_true(filtered$named_users >= 24) # Started at 24
  expect_true(filtered$active_users_1day > 0)
})

test_that("chronicle_data supports date range filtering", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))

  # Load and filter by date range (last 5 days)
  data <- chronicle_data("connect/user_totals", base_path)
  collected <- dplyr::collect(data)
  max_date <- max(collected$date)
  min_filter_date <- max_date - 4 # Last 5 days

  filtered <- data |>
    dplyr::filter(date >= min_filter_date) |>
    dplyr::collect()

  expect_equal(nrow(filtered), 5)
  expect_true(all(filtered$date >= min_filter_date))
})

test_that("chronicle_data can be used with dplyr operations", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))

  # Test various dplyr operations
  data <- chronicle_data("connect/user_totals", base_path)

  # Select columns
  result <- data |>
    dplyr::select(date, named_users) |>
    dplyr::collect()
  expect_equal(ncol(result), 2)
  expect_true(all(c("date", "named_users") %in% names(result)))

  # Arrange
  result <- data |>
    dplyr::arrange(dplyr::desc(active_users_1day)) |>
    dplyr::collect()
  # Check that arrange worked - first row should have highest active users
  expect_true(
    result$active_users_1day[1] >= result$active_users_1day[nrow(result)]
  )
  expect_true(result$active_users_1day[1] > 0)

  # Summarize
  result <- data |>
    dplyr::summarise(
      avg_users = mean(named_users, na.rm = TRUE),
      max_active = max(active_users_1day, na.rm = TRUE)
    ) |>
    dplyr::collect()
  expect_equal(nrow(result), 1)
  expect_true(result$avg_users > 0)
  expect_true(result$max_active > 0)
  expect_true(result$max_active <= result$avg_users) # Max active should be <= avg named users
})

test_that("chronicle_data returns NULL before the first file and after retention", {
  path <- withr::local_tempdir()
  metric <- file.path(path, "curated/v2/connect/heartbeats")
  for (dir in c(metric, file.path(metric, "date=2026-12-12"))) {
    dir.create(dir, recursive = TRUE)
    expect_message(
      data <- chronicle_data("connect/heartbeats", path),
      "No Parquet files.*connect/heartbeats"
    )
    expect_null(data)
  }
})

test_that("chronicle_data rejects misnamed date partitions", {
  for (name in c("day=2026-12-12", "2026-12-12")) {
    path <- withr::local_tempdir()
    partition <- file.path(path, "curated/v2/connect/heartbeats", name)
    dir.create(partition, recursive = TRUE)
    arrow::write_parquet(data.frame(x = 1), file.path(partition, "x.parquet"))
    expect_error(chronicle_data("connect/heartbeats", path), "partition")
  }
})

test_that("chronicle_data returns NULL with a message for missing datasets", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))

  # Loading a metric whose curated directory doesn't exist should not raise
  # Arrow's opaque IOError. Instead it returns NULL with a message that
  # classifies the problem as "not curated yet" and names the metric.
  expect_message(
    data <- chronicle_data("fake/metric", base_path),
    regexp = "'fake/metric' not found.*not been curated yet"
  )
  expect_null(data)
})

test_that("chronicle_data returns NULL when the base path itself is missing", {
  # A new install where the agent hasn't produced anything yet
  expect_message(
    data <- chronicle_data(
      "connect/user_totals",
      file.path(tempdir(), "does-not-exist")
    ),
    regexp = "not been curated yet"
  )
  expect_null(data)
})

test_that("chronicle_data preserves data integrity", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))

  # Load Connect user totals and verify values
  data <- chronicle_data("connect/user_totals", base_path) |>
    dplyr::arrange(date) |>
    dplyr::collect()

  # Verify we have 30 days of data
  expect_equal(nrow(data), 30)

  # Verify first row (day 1)
  expect_true(data$named_users[1] >= 24) # Should start at 24
  expect_true(data$active_users_1day[1] > 0)
  expect_true(data$publishers[1] >= 5)

  # Verify last row (day 30)
  expect_true(data$named_users[30] >= data$named_users[1]) # Should grow or stay same
  expect_true(data$active_users_1day[30] > 0)
  expect_true(data$publishers[30] >= 5)

  # Verify dates are sequential
  date_diffs <- diff(as.numeric(data$date))
  expect_true(all(date_diffs == 1)) # All dates should be 1 day apart
})

test_that("chronicle_data handles user list data correctly", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))

  # Load Connect user list
  data <- chronicle_data("connect/user_list", base_path) |>
    dplyr::collect()

  # Check user roles distribution
  role_counts <- table(data$user_role)
  expect_equal(as.integer(role_counts["viewer"]), 15L)
  expect_equal(as.integer(role_counts["publisher"]), 8L)
  expect_equal(as.integer(role_counts["administrator"]), 3L)

  # Check that we have active and inactive users
  expect_true(any(data$active_today == TRUE))
  expect_true(any(data$active_today == FALSE))

  # Check environment field (should include NAs)
  expect_true(any(is.na(data$environment)))
  expect_true(any(!is.na(data$environment)))
})
