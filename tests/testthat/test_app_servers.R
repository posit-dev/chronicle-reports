# Server-level tests for the Connect and Workbench apps
#
# These tests verify that:
# 1. Download helper functions produce correct UI structures
# 2. Download handlers produce valid CSV content
# 3. Empty/NULL data states are handled gracefully
# 4. Filters offer choices that match the data and return matching rows

# ============================================================
# Helper: source an app file in its own environment so we can
# call the sub-server functions and helpers without collisions.
# ============================================================
source_app_env <- function(app_name, bp) {
  env <- new.env(parent = globalenv())

  app_file <- system.file(
    "apps",
    app_name,
    "app.R",
    package = "chronicle.reports"
  )

  # Set CHRONICLE_BASE_PATH so the sourced app picks
  # up sample data instead of the default system path.
  withr::with_envvar(
    c(CHRONICLE_BASE_PATH = bp),
    source(app_file, local = env)
  )
  env
}

# Helper: wrap a sub-server function that takes extra arguments
# beyond (input, output, session) into a plain
# (input, output, session) function that testServer() can call.
wrap_server <- function(server_fn, ...) {
  extra_args <- list(...)
  function(input, output, session) {
    do.call(
      server_fn,
      c(list(input, output, session), extra_args)
    )
  }
}

# Helper: safely read a CSV that might be empty (0 rows).
# write.csv(data.frame(), ...) writes an empty file that
# read.csv chokes on. Return a 0-row data.frame in that case.
read_csv_safe <- function(path) {
  tryCatch(
    utils::read.csv(path),
    error = function(e) data.frame()
  )
}

# ============================================================
# Tests for download UI helper functions
# ============================================================

test_that("card_header_with_download produces correct structure", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("connect", base_path)

  header <- env$card_header_with_download("My Table", "dl_table")
  expect_s3_class(header, "shiny.tag")

  html <- as.character(header)
  expect_true(grepl("My Table", html))
  expect_true(grepl("dl_table", html))
  expect_true(grepl("display: flex", html))
  expect_true(grepl("gap: 16px", html))
})

test_that("card_header_with_download supports subtitle_output", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("connect", base_path)

  subtitle <- shiny::span("as of 2025-01-01")
  header <- env$card_header_with_download(
    "Title",
    "dl_id",
    subtitle_output = subtitle
  )
  html <- as.character(header)
  expect_true(grepl("Title", html))
  expect_true(grepl("as of 2025-01-01", html))
})

test_that("card_header_with_chart_downloads has popover with two links", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("connect", base_path)

  header <- env$card_header_with_chart_downloads(
    "My Chart",
    "dl_chart",
    "dl_raw"
  )
  html <- as.character(header)
  expect_true(grepl("My Chart", html))
  expect_true(grepl("dl_chart", html))
  expect_true(grepl("dl_raw", html))
  expect_true(grepl("Chart data", html))
  expect_true(grepl("Raw data", html))
  expect_true(grepl("gap: 16px", html))
})

# ============================================================
# Tests for Connect app download handlers
# ============================================================

test_that("Connect: user trends download handlers work", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("connect", base_path)

  raw_data <- chronicle_data(
    "connect/user_totals",
    base_path
  ) |>
    dplyr::collect()
  date_range <- c(
    min(raw_data$date),
    max(raw_data$date)
  )

  shiny::testServer(
    wrap_server(
      env$users_overview_server,
      shiny::reactive(raw_data)
    ),
    {
      session$setInputs(
        users_overview_date_range = date_range
      )

      # Chart download
      f <- output$download_user_trends_chart
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)
      expect_true("metric" %in% names(csv))

      # Raw download
      f <- output$download_user_trends_raw
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)
      expect_true("named_users" %in% names(csv))

      # DOW chart download
      f <- output$download_user_dow_chart
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)
      expect_true("day_of_week" %in% names(csv))

      # DOW raw download
      f <- output$download_user_dow_raw
      expect_true(file.exists(f))

      # Filename convention
      f <- output$download_user_trends_chart
      fn <- basename(f)
      expect_true(grepl(
        "^chronicle_connect_user_trends_chart_",
        fn
      ))
      expect_true(grepl("\\.csv$", fn))
    }
  )
})

test_that("Connect: users list download works", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("connect", base_path)

  user_list <- chronicle_data(
    "connect/user_list",
    base_path
  ) |>
    dplyr::collect()

  shiny::testServer(
    wrap_server(
      env$users_list_server,
      shiny::reactive(user_list)
    ),
    {
      session$setInputs(
        users_list_environment = "All",
        users_list_role = "All"
      )

      f <- output$download_users_list
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)
      expect_true("username" %in% names(csv))
      expect_true("user_role" %in% names(csv))
    }
  )
})

test_that("Connect: content downloads work", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("connect", base_path)

  content_totals <- chronicle_data(
    "connect/content_totals",
    base_path
  ) |>
    dplyr::collect()
  date_range <- c(
    min(content_totals$date),
    max(content_totals$date)
  )

  shiny::testServer(
    wrap_server(
      env$content_overview_server,
      shiny::reactive(content_totals)
    ),
    {
      session$setInputs(
        content_overview_date_range = date_range,
        content_overview_environment = "All",
        content_overview_type = "All"
      )

      f <- output$download_content_trends_chart
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)

      f <- output$download_content_trends_raw
      expect_true(file.exists(f))

      f <- output$download_content_type_chart
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)
      expect_true("content_type" %in% names(csv))

      f <- output$download_content_type_raw
      expect_true(file.exists(f))
    }
  )
})

test_that("Connect: content hits overview downloads work", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("connect", base_path)

  hits <- chronicle_data(
    "connect/content_hits_totals_by_user",
    base_path
  ) |>
    dplyr::collect()
  date_range <- c(
    min(hits$date),
    max(hits$date)
  )

  shiny::testServer(
    wrap_server(
      env$content_hits_overview_server,
      shiny::reactive(hits)
    ),
    {
      session$setInputs(
        content_hits_overview_date_range = date_range,
        content_hits_overview_environment = "All"
      )

      f <- output$download_content_hits_chart
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)

      f <- output$download_content_hits_raw
      expect_true(file.exists(f))

      f <- output$download_content_hits_unique_chart
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)

      f <- output$download_content_hits_unique_raw
      expect_true(file.exists(f))
    }
  )
})

test_that("Connect: content hits by user download works", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("connect", base_path)

  hits <- chronicle_data(
    "connect/content_hits_totals_by_user",
    base_path
  ) |>
    dplyr::collect()
  content_list <- chronicle_data(
    "connect/content_list",
    base_path
  ) |>
    dplyr::collect()
  user_list <- chronicle_data(
    "connect/user_list",
    base_path
  ) |>
    dplyr::collect()
  date_range <- c(
    min(hits$date),
    max(hits$date)
  )

  shiny::testServer(
    wrap_server(
      env$content_hits_by_user_server,
      shiny::reactive(hits),
      shiny::reactive(content_list),
      shiny::reactive(user_list)
    ),
    {
      session$setInputs(
        content_hits_by_user_date_range = date_range,
        content_hits_by_user_environment = "All"
      )

      f <- output$download_content_hits_by_user
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)
    }
  )
})

test_that("Connect: content list download works", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("connect", base_path)

  user_list <- chronicle_data(
    "connect/user_list",
    base_path
  ) |>
    dplyr::collect()
  content_list <- chronicle_data(
    "connect/content_list",
    base_path
  ) |>
    dplyr::collect()

  shiny::testServer(
    wrap_server(
      env$content_list_server,
      shiny::reactive(user_list),
      shiny::reactive(content_list)
    ),
    {
      session$setInputs(
        content_list_environment = "All",
        content_list_type = "All",
        content_list_owner = "All"
      )

      f <- output$download_content_list
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)
    }
  )
})

# ============================================================
# Tests for Connect download handlers with empty data
# ============================================================

test_that("Connect: downloads handle NULL data gracefully", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("connect", base_path)

  shiny::testServer(
    wrap_server(
      env$users_overview_server,
      shiny::reactive(NULL)
    ),
    {
      # Chart download with NULL data should produce CSV
      f <- output$download_user_trends_chart
      expect_true(file.exists(f))
      csv <- read_csv_safe(f)
      expect_equal(nrow(csv), 0)

      f <- output$download_user_dow_chart
      expect_true(file.exists(f))
      csv <- read_csv_safe(f)
      expect_equal(nrow(csv), 0)
    }
  )
})

test_that("Connect: downloads keep headers when range has no rows", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("connect", base_path)

  raw_data <- chronicle_data(
    "connect/user_totals",
    base_path
  ) |>
    dplyr::collect()

  shiny::testServer(
    wrap_server(
      env$users_overview_server,
      shiny::reactive(raw_data)
    ),
    {
      # A real data source with a date range that matches no rows: the CSV
      # must still parse (read.csv errors on fully empty files) and carry
      # the chart columns, so 0-row downloads stay usable.
      session$setInputs(
        users_overview_date_range = c(
          as.Date("1990-01-01"),
          as.Date("1990-01-02")
        )
      )

      f <- output$download_user_trends_chart
      csv <- utils::read.csv(f)
      expect_equal(nrow(csv), 0)
      expect_true(all(c("date", "metric", "value") %in% names(csv)))

      f <- output$download_user_trends_raw
      csv <- utils::read.csv(f)
      expect_equal(nrow(csv), 0)
      expect_true("named_users" %in% names(csv))

      f <- output$download_user_dow_chart
      csv <- utils::read.csv(f)
      expect_equal(nrow(csv), 0)
      expect_true(all(
        c("day_of_week", "avg_active_users") %in% names(csv)
      ))
    }
  )
})

test_that("Connect: users list handles NULL data gracefully", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("connect", base_path)

  shiny::testServer(
    wrap_server(
      env$users_list_server,
      shiny::reactive(NULL)
    ),
    {
      session$setInputs(
        users_list_environment = "All",
        users_list_role = "All"
      )

      f <- output$download_users_list
      expect_true(file.exists(f))
      csv <- read_csv_safe(f)
      expect_equal(nrow(csv), 0)
    }
  )
})

# ============================================================
# Tests for Workbench app download handlers
# ============================================================

test_that("Workbench: user trends downloads work", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("workbench", base_path)

  raw_data <- chronicle_data(
    "workbench/user_totals",
    base_path
  ) |>
    dplyr::collect()
  date_range <- c(
    min(raw_data$date),
    max(raw_data$date)
  )

  # Workbench users_overview_server takes only
  # (input, output, session) but reads data via base_path
  # from its closure. We wrap to ensure the correct
  # base_path is in scope.
  wb_server <- function(input, output, session) {
    env$users_overview_server(input, output, session)
  }

  shiny::testServer(
    wb_server,
    {
      session$setInputs(
        users_overview_date_range = date_range
      )

      # Chart download
      f <- output$download_user_trends_chart
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)
      expect_true("metric" %in% names(csv))

      # Raw download
      f <- output$download_user_trends_raw
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)
      expect_true("named_users" %in% names(csv))

      # DOW chart download
      f <- output$download_user_dow_chart
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)
      expect_true("day_of_week" %in% names(csv))

      # DOW raw download
      f <- output$download_user_dow_raw
      expect_true(file.exists(f))

      # Filename convention
      f <- output$download_user_trends_chart
      fn <- basename(f)
      expect_true(grepl(
        "^chronicle_workbench_user_trends_chart_",
        fn
      ))
      expect_true(grepl("\\.csv$", fn))
    }
  )
})

# Helper: build a testServer()-ready Workbench user_list_server. It takes the
# shared user-list snapshot reactive (loaded by the main server in the app);
# recreate it here from the sample data.
workbench_user_list_server <- function(env, base_path) {
  user_list_data <- shiny::reactive({
    ds <- chronicle_data("workbench/user_list", base_path)
    max_date <- ds |>
      dplyr::summarise(max_date = max(date, na.rm = TRUE)) |>
      dplyr::collect() |>
      dplyr::pull(max_date)
    ds |>
      dplyr::filter(date == max_date) |>
      dplyr::collect()
  })
  wrap_server(env$user_list_server, user_list_data)
}

test_that("Workbench: user list download works", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("workbench", base_path)

  shiny::testServer(
    workbench_user_list_server(env, base_path),
    {
      session$setInputs(
        user_list_environment = "All",
        user_list_role = "All",
        user_list_search = ""
      )

      f <- output$download_user_list
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)
      expect_true("username" %in% names(csv))
      expect_true("user_role" %in% names(csv))
      expect_true("environment" %in% names(csv))
      expect_true("last_active_at" %in% names(csv))
    }
  )
})

test_that("Workbench: user list role filter matches data roles", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("workbench", base_path)

  # Capture the choices the server pushes to the Role dropdown
  role_choices <- NULL
  local_mocked_bindings(
    updateSelectInput = function(session, input_id, ..., choices = NULL) {
      if (input_id == "user_list_role") {
        role_choices <<- choices
      }
    },
    .package = "shiny"
  )

  shiny::testServer(
    workbench_user_list_server(env, base_path),
    {
      session$setInputs(
        user_list_environment = "All",
        user_list_role = "All",
        user_list_search = ""
      )

      # Chronicle records Workbench roles as User / Administrator / Superuser
      expect_equal(role_choices[1], "All")
      expect_setequal(
        role_choices,
        c("All", "User", "Administrator", "Superuser")
      )

      # Every offered role returns only, and at least one, matching user
      for (role in setdiff(role_choices, "All")) {
        session$setInputs(user_list_role = role)
        csv <- read_csv_safe(output$download_user_list)
        expect_gt(nrow(csv), 0, label = paste("rows for role", role))
        expect_true(all(csv$user_role == role))
      }
    }
  )
})

test_that("Workbench: sessions overview downloads work", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("workbench", base_path)

  sessions <- chronicle_data(
    "workbench/session_start_totals",
    base_path
  ) |>
    dplyr::collect()
  duration_ds <- chronicle_data(
    "workbench/session_duration",
    base_path
  )
  date_range <- c(
    min(sessions$date),
    max(sessions$date)
  )

  shiny::testServer(
    wrap_server(
      env$sessions_overview_server,
      shiny::reactive(sessions),
      shiny::reactive(duration_ds)
    ),
    {
      session$setInputs(
        sessions_overview_date_range = date_range,
        sessions_overview_environment = "All"
      )

      # Trend chart download (daily counts per session type)
      f <- output$download_sessions_trend_chart
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)
      expect_true("session_type" %in% names(csv))
      expect_true("sessions_started" %in% names(csv))

      # Trend raw download
      f <- output$download_sessions_trend_raw
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)

      # Startup duration chart downloads (weighted daily values)
      f <- output$download_startup_median_chart
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)
      expect_true("value" %in% names(csv))

      f <- output$download_startup_p95_chart
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)

      # Startup duration raw downloads
      f <- output$download_startup_median_raw
      expect_true(file.exists(f))
      f <- output$download_startup_p95_raw
      expect_true(file.exists(f))

      # Filename convention
      fn <- basename(output$download_sessions_trend_chart)
      expect_true(grepl(
        "^chronicle_workbench_sessions_trend_chart_",
        fn
      ))
      expect_true(grepl("\\.csv$", fn))
    }
  )
})

test_that("Workbench: user detail timeline downloads work", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("workbench", base_path)

  duration_ds <- chronicle_data(
    "workbench/session_duration",
    base_path
  )
  guid <- duration_ds |>
    dplyr::distinct(user_guid) |>
    dplyr::collect() |>
    dplyr::pull(user_guid) |>
    sort()
  guid <- guid[1]

  shiny::testServer(
    wrap_server(
      env$sessions_user_detail_server,
      shiny::reactive(duration_ds),
      shiny::reactive(NULL)
    ),
    {
      session$setInputs(user_detail_user = guid)

      # Timeline chart download (plotted sessions)
      f <- output$download_user_detail_timeline_chart
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)
      expect_true("session_started_at" %in% names(csv))
      expect_true("session_ended_at" %in% names(csv))

      # Timeline raw download (all of the user's sessions)
      f <- output$download_user_detail_timeline_raw
      expect_true(file.exists(f))
      csv <- utils::read.csv(f)
      expect_true(nrow(csv) > 0)
    }
  )
})

# ============================================================
# Tests for Workbench download handlers with empty data
# ============================================================

test_that("Workbench: downloads handle empty data gracefully", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("workbench", base_path)

  wb_server <- function(input, output, session) {
    env$users_overview_server(input, output, session)
  }

  shiny::testServer(
    wb_server,
    {
      # Set a date range that yields no data
      session$setInputs(
        users_overview_date_range = c(
          as.Date("1990-01-01"),
          as.Date("1990-01-02")
        )
      )

      f <- output$download_user_trends_chart
      expect_true(file.exists(f))
      csv <- read_csv_safe(f)
      expect_equal(nrow(csv), 0)

      f <- output$download_user_dow_chart
      expect_true(file.exists(f))
      csv <- read_csv_safe(f)
      expect_equal(nrow(csv), 0)
    }
  )
})

test_that("Workbench: sessions overview downloads handle empty data", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("workbench", base_path)

  shiny::testServer(
    wrap_server(
      env$sessions_overview_server,
      shiny::reactive(NULL),
      shiny::reactive(NULL)
    ),
    {
      session$setInputs(
        sessions_overview_date_range = c(
          as.Date("1990-01-01"),
          as.Date("1990-01-02")
        ),
        sessions_overview_environment = "All"
      )

      f <- output$download_sessions_trend_chart
      expect_true(file.exists(f))
      csv <- read_csv_safe(f)
      expect_equal(nrow(csv), 0)

      f <- output$download_startup_median_chart
      expect_true(file.exists(f))
      csv <- read_csv_safe(f)
      expect_equal(nrow(csv), 0)

      f <- output$download_startup_p95_chart
      expect_true(file.exists(f))
      csv <- read_csv_safe(f)
      expect_equal(nrow(csv), 0)
    }
  )
})

test_that("Workbench: sessions downloads keep headers when range has no rows", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("workbench", base_path)

  sessions <- chronicle_data(
    "workbench/session_start_totals",
    base_path
  ) |>
    dplyr::collect()
  duration_ds <- chronicle_data(
    "workbench/session_duration",
    base_path
  )

  shiny::testServer(
    wrap_server(
      env$sessions_overview_server,
      shiny::reactive(sessions),
      shiny::reactive(duration_ds)
    ),
    {
      # A real data source with a date range that matches no rows: the CSV
      # must still parse (read.csv errors on fully empty files) and carry
      # the chart columns, so 0-row downloads stay usable.
      session$setInputs(
        sessions_overview_date_range = c(
          as.Date("1990-01-01"),
          as.Date("1990-01-02")
        ),
        sessions_overview_environment = "All"
      )

      f <- output$download_sessions_trend_chart
      csv <- utils::read.csv(f)
      expect_equal(nrow(csv), 0)
      expect_true(all(
        c("date", "session_type", "sessions_started") %in% names(csv)
      ))

      f <- output$download_sessions_trend_raw
      csv <- utils::read.csv(f)
      expect_equal(nrow(csv), 0)
      expect_true("sessions_started" %in% names(csv))

      f <- output$download_startup_median_chart
      csv <- utils::read.csv(f)
      expect_equal(nrow(csv), 0)
      expect_true(all(c("date", "session_type", "value") %in% names(csv)))

      f <- output$download_startup_p95_chart
      csv <- utils::read.csv(f)
      expect_equal(nrow(csv), 0)
      expect_true(all(c("date", "session_type", "value") %in% names(csv)))
    }
  )
})

# ============================================================
# User lookups and anonymous hits
# ============================================================

test_that("Workbench: daily user lookup names every session user", {
  base_path <- create_sample_chronicle_data()
  on.exit(unlink(base_path, recursive = TRUE))
  env <- source_app_env("workbench", base_path)

  session_guids <- c(
    chronicle_data("workbench/session_duration", base_path) |>
      dplyr::distinct(user_guid) |>
      dplyr::collect() |>
      dplyr::pull(user_guid),
    chronicle_data("workbench/session_start_totals_by_user", base_path) |>
      dplyr::distinct(user_guid) |>
      dplyr::collect() |>
      dplyr::pull(user_guid)
  )

  # Raw pwb_users keeps the Unix uid in `id`, so the lookup keys on `guid`
  names_by_guid <- env$username_lookup(
    env$daily_user_lookup("pwb_users", base_path, id_col = "guid")
  )
  expect_true(all(session_guids %in% names_by_guid$user_guid))

  # Keying on `id` would name no session user
  by_uid <- env$username_lookup(
    env$daily_user_lookup("pwb_users", base_path, id_col = "id")
  )
  expect_false(any(session_guids %in% by_uid$user_guid))
})

# ============================================================
# Missing-data notice
# ============================================================

test_that("missing-data notice says how to set the data location", {
  notices <- list()
  local_mocked_bindings(
    showNotification = function(ui, ...) {
      notices[[length(notices) + 1]] <<- as.character(ui)
    },
    .package = "shiny"
  )

  for (app in c("connect", "workbench")) {
    notices <- list()
    env <- source_app_env(app, "/no/such/chronicle")
    shiny::withReactiveDomain(
      shiny::MockShinySession$new(),
      env$notify_missing_dataset("fake/metric")
    )

    expect_length(notices, 1)
    expect_match(notices[[1]], "/no/such/chronicle", fixed = TRUE, info = app)
    expect_match(notices[[1]], "CHRONICLE_BASE_PATH", fixed = TRUE, info = app)
    expect_match(notices[[1]], "s3://", fixed = TRUE, info = app)
  }
})

test_that("missing-data notice explains data the content cannot read", {
  skip_on_os("windows")
  skip_if(Sys.info()[["effective_user"]] == "root", "root can read any file")

  # Chronicle's default permissions let any account list the top directory,
  # but not the directories inside it.
  base <- withr::local_tempdir()
  curated <- file.path(base, "curated")
  dir.create(file.path(curated, "v2", "fake", "metric"), recursive = TRUE)
  Sys.chmod(curated, "0000")
  withr::defer(Sys.chmod(curated, "0700"))

  notices <- list()
  local_mocked_bindings(
    showNotification = function(ui, ...) {
      notices[[length(notices) + 1]] <<- as.character(ui)
    },
    .package = "shiny"
  )

  for (app in c("connect", "workbench")) {
    notices <- list()
    env <- source_app_env(app, base)
    shiny::withReactiveDomain(
      shiny::MockShinySession$new(),
      env$notify_missing_dataset("fake/metric")
    )

    expect_length(notices, 1)
    expect_match(notices[[1]], curated, fixed = TRUE, info = app)
    expect_match(notices[[1]], "permission", fixed = TRUE, info = app)
    expect_match(notices[[1]], "posit-chronicle", fixed = TRUE, info = app)
    expect_no_match(notices[[1]], "CHRONICLE_BASE_PATH", fixed = TRUE)
  }
})

test_that("unreadable_data_path() only reports permission problems", {
  base <- withr::local_tempdir()
  dir.create(file.path(base, "readable", "date=2026-01-01"), recursive = TRUE)
  for (app in c("connect", "workbench")) {
    env <- source_app_env(app, base)
    expect_null(env$unreadable_data_path(file.path(base, "a", "b")))
    expect_null(env$unreadable_data_path(file.path(base, "readable")))
    expect_null(env$unreadable_data_path("/no/such/chronicle/curated"))
    expect_null(env$unreadable_data_path("s3://bucket/prefix/curated"))
  }
})

# Run code while a file or directory has the given permissions.
with_mode <- function(path, mode, code) {
  original <- file.mode(path)
  Sys.chmod(path, mode)
  on.exit(Sys.chmod(path, original))
  force(code)
}

test_that("unreadable_data_path() finds what blocks access to a dataset", {
  skip_on_os("windows")
  skip_if(Sys.info()[["effective_user"]] == "root", "root can read any file")

  dataset <- file.path(withr::local_tempdir(), "metric")
  partition <- file.path(dataset, "date=2026-01-01")
  dir.create(partition, recursive = TRUE)
  data_file <- file.path(partition, "a.parquet")
  file.create(data_file)

  for (app in c("connect", "workbench")) {
    env <- source_app_env(app, dirname(dataset))
    for (path in c(dataset, partition, data_file)) {
      with_mode(path, "0000", {
        expect_equal(env$unreadable_data_path(dataset), path, info = app)
      })
    }

    # Execute permission alone is enough to know that a child does not exist,
    # but not to list the directory.
    with_mode(dataset, "0100", {
      expect_null(env$unreadable_data_path(file.path(dataset, "typo")))
      expect_equal(env$unreadable_data_path(dataset), dataset, info = app)
    })
  }
})

test_that("every loader explains a dataset that it cannot read", {
  skip_on_os("windows")
  skip_if(Sys.info()[["effective_user"]] == "root", "root can read any file")

  notices <- list()
  local_mocked_bindings(
    showNotification = function(ui, ..., id = NULL) {
      notices[[id]] <<- as.character(ui)
    },
    .package = "shiny"
  )

  metrics <- list(
    connect = c(
      "user_totals",
      "user_list",
      "content_totals",
      "content_list",
      "content_hits_totals_by_user"
    ),
    workbench = c(
      "user_totals",
      "user_list",
      "session_start_totals",
      "session_start_totals_by_user",
      "session_duration"
    )
  )
  for (app in names(metrics)) {
    base <- withr::local_tempdir()
    datasets <- file.path(base, "curated", "v2", app, metrics[[app]])
    for (dataset in datasets) {
      dir.create(dataset, recursive = TRUE)
    }
    notices <- list()
    env <- source_app_env(app, base)

    Sys.chmod(datasets, "0000")
    # Visiting every tab runs every loader.
    tabs <- if (app == "connect") {
      c(
        "users_overview",
        "users_list",
        "content_overview",
        "content_list",
        "content_hits_overview",
        "content_hits_by_user"
      )
    } else {
      c(
        "users_overview",
        "user_list",
        "sessions_overview",
        "sessions_duration",
        "sessions_by_user",
        "sessions_user_detail"
      )
    }
    suppressMessages(suppressWarnings(
      shiny::testServer(env$server, {
        for (tab in tabs) {
          session$setInputs(main_nav = tab)
        }
        loaders <- if (app == "connect") {
          list(
            all_user_totals,
            all_user_list,
            all_content_totals,
            all_content_list,
            all_content_hits_by_user
          )
        } else {
          list(user_list_data, sessions_data, duration_data)
        }
        for (loader in loaders) {
          expect_null(loader())
        }
      })
    ))
    Sys.chmod(datasets, "0755")

    expect_named(notices, "chronicle-unreadable-datasets", info = app)
    for (metric in metrics[[app]]) {
      expect_match(
        notices[["chronicle-unreadable-datasets"]],
        paste0("'", app, "/", metric, "'"),
        fixed = TRUE,
        info = app
      )
    }
  }
})

test_that("errors unrelated to permissions show no permission notice", {
  notices <- 0
  local_mocked_bindings(
    showNotification = function(...) notices <<- notices + 1,
    .package = "shiny"
  )
  base <- withr::local_tempdir()
  for (app in c("connect", "workbench")) {
    dataset <- file.path(base, "curated", "v2", app, "user_totals")
    dir.create(dataset, recursive = TRUE)
    writeLines("not parquet", file.path(dataset, "a.parquet"))
    env <- source_app_env(app, base)
    shiny::withReactiveDomain(
      shiny::MockShinySession$new(),
      expect_false(env$notify_unreadable_dataset(paste0(app, "/user_totals")))
    )
  }
  expect_equal(notices, 0)
})

test_that("missing and unreadable datasets get separate notices", {
  skip_on_os("windows")
  skip_if(Sys.info()[["effective_user"]] == "root", "root can read any file")

  notices <- list()
  local_mocked_bindings(
    showNotification = function(ui, ..., id = NULL) {
      notices[[id]] <<- as.character(ui)
    },
    .package = "shiny"
  )
  base <- withr::local_tempdir()
  locked <- file.path(base, "curated", "v2", "fake", "locked")
  dir.create(locked, recursive = TRUE)

  for (app in c("connect", "workbench")) {
    notices <- list()
    env <- source_app_env(app, base)
    with_mode(locked, "0000", {
      shiny::withReactiveDomain(shiny::MockShinySession$new(), {
        env$notify_missing_dataset("fake/missing")
        env$notify_unreadable_dataset("fake/locked")
      })
    })

    expect_length(notices, 2)
    missing <- notices[["chronicle-missing-datasets"]]
    unreadable <- notices[["chronicle-unreadable-datasets"]]
    expect_match(missing, "fake/missing", fixed = TRUE, info = app)
    expect_no_match(missing, "fake/locked", fixed = TRUE)
    expect_match(unreadable, "fake/locked", fixed = TRUE, info = app)
    expect_no_match(unreadable, "fake/missing", fixed = TRUE)
  }
})

test_that("collecting unreadable session durations shows the notice", {
  notified <- character()
  env <- source_app_env("workbench", withr::local_tempdir())
  env$notify_unreadable_dataset <- function(metric) {
    notified <<- c(notified, metric)
  }
  local_mocked_bindings(
    collect = function(...) stop("IOError"),
    .package = "dplyr"
  )
  expect_null(suppressMessages(env$collect_or_null(data.frame(), "test")))
  expect_equal(notified, "workbench/session_duration")
})

test_that("the permission notice lists each blocked path once", {
  skip_on_os("windows")
  skip_if(Sys.info()[["effective_user"]] == "root", "root can read any file")

  notices <- list()
  local_mocked_bindings(
    showNotification = function(ui, ..., id = NULL) {
      notices[[id]] <<- as.character(ui)
    },
    .package = "shiny"
  )
  base <- withr::local_tempdir()
  parent <- file.path(base, "curated", "v2", "fake")
  datasets <- file.path(parent, c("one", "two"))
  for (dataset in datasets) {
    dir.create(dataset, recursive = TRUE)
  }
  count_path <- function(path) {
    text <- notices[["chronicle-unreadable-datasets"]]
    matches <- gregexpr(paste0("'", path, "'"), text, fixed = TRUE)
    lengths(regmatches(text, matches))
  }

  for (app in c("connect", "workbench")) {
    env <- source_app_env(app, base)
    notify_both <- function() {
      shiny::withReactiveDomain(shiny::MockShinySession$new(), {
        env$notify_unreadable_dataset("fake/one")
        env$notify_unreadable_dataset("fake/two")
      })
    }

    with_mode(datasets, "0000", notify_both())
    expect_equal(count_path(datasets[[1]]), 1, info = app)
    expect_equal(count_path(datasets[[2]]), 1, info = app)

    with_mode(parent, "0000", notify_both())
    expect_equal(count_path(parent), 1, info = app)
  }
})
