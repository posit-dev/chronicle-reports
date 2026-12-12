# Tests for the usage app: its chart-data helpers and its server.
#
# The server tests load the app from an exported JSON file with a fixed window,
# so they do not depend on the current date.

source_usage_app <- function() {
  env <- new.env(parent = globalenv())
  app_file <- system.file(
    "apps",
    "usage",
    "app.R",
    package = "chronicle.reports"
  )
  withr::with_envvar(
    c(CHRONICLE_BASE_PATH = withr::local_tempdir(), CHRONICLE_USAGE_FILE = ""),
    source(app_file, local = env)
  )
  env
}

# Export the fixture to a file and return its path along with the tables
usage_export_file <- function(frame = parent.frame()) {
  path <- create_usage_fixture()
  withr::defer(unlink(path, recursive = TRUE), envir = frame)
  tables <- chronicle_usage_data(path, today = USAGE_TEST_TODAY)
  file <- withr::local_tempfile(fileext = ".json", .local_envir = frame)
  chronicle_usage_to_json(tables, file)
  list(file = file, tables = tables)
}

test_that("usage_series fills empty months with zero", {
  env <- source_usage_app()
  months <- seq(as.Date("2026-09-01"), as.Date("2026-11-01"), by = "month")
  data <- dplyr::tibble(
    month = as.Date("2026-10-01"),
    product_id = "p1",
    users = 4
  )

  out <- env$usage_series(data, "users", months)

  expect_equal(out$month, months)
  expect_equal(out$value, c(0, 4, 0))
})

test_that("usage_series returns one series per product id", {
  env <- source_usage_app()
  months <- as.Date(c("2026-10-01", "2026-11-01"))
  data <- dplyr::tibble(
    month = as.Date(c("2026-10-01", "2026-11-01", "2026-11-01")),
    product_id = c("p1", "p1", "p2"),
    users = c(4, 6, 9)
  )

  out <- env$usage_series(data, "users", months)

  expect_equal(nrow(out), 4L)
  expect_equal(out$value[out$product_id == "p1"], c(4, 6))
  expect_equal(out$value[out$product_id == "p2"], c(0, 9))
})

test_that("usage_series gives every product id every group", {
  env <- source_usage_app()
  months <- as.Date(c("2026-10-01", "2026-11-01"))
  data <- dplyr::tibble(
    month = as.Date(c("2026-10-01", "2026-11-01", "2026-11-01")),
    product_id = c("p1", "p1", "p2"),
    app_mode = c("shiny", "quarto", "shiny"),
    hits = c(3, 5, 7)
  )

  out <- env$usage_series(data, "hits", months, group = "app_mode")

  # 2 products x 2 groups x 2 months
  expect_equal(nrow(out), 8L)
  p1_shiny <- out[out$product_id == "p1" & out$app_mode == "shiny", ]
  expect_equal(p1_shiny$value, c(3, 0))
  p2_quarto <- out[out$product_id == "p2" & out$app_mode == "quarto", ]
  expect_equal(p2_quarto$value, c(0, 0))
})

test_that("usage_series copes with no rows", {
  env <- source_usage_app()
  months <- as.Date(c("2026-10-01", "2026-11-01"))
  data <- dplyr::tibble(
    month = as.Date(character()),
    product_id = character(),
    users = numeric()
  )

  out <- env$usage_series(data, "users", months)
  expect_false(env$usage_has_data(out))

  grouped <- env$usage_series(
    dplyr::mutate(data, app_mode = character()),
    "users",
    months,
    group = "app_mode"
  )
  expect_false(env$usage_has_data(grouped))
})

test_that("a name keeps its color however the chart is filtered", {
  env <- source_usage_app()

  all <- env$usage_colors(c("shiny", "quarto", "static"))
  some <- env$usage_colors(c("shiny", "static"))

  expect_equal(all[["static"]], env$SERIES_COLORS[3])
  expect_equal(some[["static"]], env$SERIES_COLORS[2])
  # colors depend only on the names in the chart, so the same chart always matches
  expect_equal(env$usage_colors(c("static", "shiny")), some)
})

test_that("stacked charts get taller with more product ids", {
  env <- source_usage_app()
  one <- dplyr::tibble(product_id = "p1")
  four <- dplyr::tibble(product_id = paste0("p", 1:4))

  expect_equal(env$usage_panel_height(one), 340)
  expect_equal(env$usage_panel_height(four), 4 * env$PANEL_HEIGHT)
})

test_that("a stacked chart without product ids has a plain y-axis title", {
  env <- source_usage_app()
  months <- as.Date(c("2026-10-01", "2026-11-01"))
  data <- dplyr::tibble(
    month = months[1],
    product_id = "(unspecified)",
    app_mode = "shiny",
    deployments = 3
  )
  series <- env$usage_series(data, "deployments", months, group = "app_mode")
  chart <- plotly::plotly_build(env$usage_stacked_chart(
    series,
    months,
    "app_mode",
    "Deployments"
  ))
  title <- chart$x$layout$yaxis$title
  expect_equal(if (is.list(title)) title$text else title, "Deployments")
  expect_length(chart$x$layout$annotations, 0L)
})

test_that("charts build for several product ids", {
  env <- source_usage_app()
  tables <- usage_export_file()$tables
  months <- env$usage_window_months(tables)

  line <- env$usage_series(
    tables$active_users[tables$active_users$product == "connect", ],
    "users",
    months
  )
  expect_s3_class(env$usage_line_chart(line, months, "Active users"), "plotly")

  stacked <- env$usage_series(
    tables$content_hits,
    "hits",
    months,
    group = "app_mode"
  )
  chart <- plotly::plotly_build(env$usage_stacked_chart(
    stacked,
    months,
    "app_mode",
    "Hits"
  ))
  # one trace per product id and content type
  expect_equal(length(chart$x$data), 2 * 2)
  # only the first panel contributes to the legend
  shown <- vapply(
    chart$x$data,
    function(trace) isTRUE(trace$showlegend),
    logical(1)
  )
  expect_equal(sum(shown), 2L)
})

test_that("the month still in progress is flagged on the axis", {
  env <- source_usage_app()
  months <- as.Date(c("2026-10-01", "2026-11-01"))

  labels <- env$usage_month_labels(months, today = as.Date("2026-11-06"))

  expect_equal(labels, c("Oct 2026", "Nov 2026*"))
})

test_that("the window covers 12 months even when only some have data", {
  env <- source_usage_app()
  tables <- usage_export_file()$tables

  months <- env$usage_window_months(tables)

  expect_length(months, 12L)
  expect_equal(months[1], as.Date("2025-12-01"))
  expect_equal(months[12], as.Date("2026-11-01"))
})

test_that("load_usage_tables reads CHRONICLE_USAGE_FILE when set", {
  env <- source_usage_app()
  exported <- usage_export_file()

  loaded <- withr::with_envvar(
    c(CHRONICLE_USAGE_FILE = exported$file),
    env$load_usage_tables()
  )

  expect_equal(loaded, exported$tables)
})

test_that("the server serves a download that rebuilds the report", {
  env <- source_usage_app()
  exported <- usage_export_file()

  withr::with_envvar(c(CHRONICLE_USAGE_FILE = exported$file), {
    shiny::testServer(env$server, {
      downloaded <- output$download_data
      expect_true(file.exists(downloaded))
      expect_equal(chronicle_usage_from_json(downloaded), exported$tables)
    })
  })
})

test_that("the server renders every chart with several product ids", {
  env <- source_usage_app()
  exported <- usage_export_file()

  withr::with_envvar(c(CHRONICLE_USAGE_FILE = exported$file), {
    shiny::testServer(env$server, {
      session$setInputs(
        hits_group = "authenticated",
        deployments_metric = "deployments"
      )
      for (id in c(
        "connect_active_users",
        "workbench_active_users",
        "content_hits",
        "content_deployments",
        "sessions",
        "connect_servers",
        "workbench_servers"
      )) {
        expect_no_error(output[[id]])
        expect_no_error(output[[paste0(id, "_plot")]])
      }

      session$setInputs(
        hits_group = "app_mode",
        deployments_metric = "unique_content"
      )
      expect_no_error(output$content_hits)
      expect_no_error(output$content_deployments)
    })
  })
})

test_that("the chart for two products is sized for two panels", {
  env <- source_usage_app()
  exported <- usage_export_file()

  withr::with_envvar(c(CHRONICLE_USAGE_FILE = exported$file), {
    shiny::testServer(env$server, {
      session$setInputs(hits_group = "authenticated")
      # the fixture has Connect hits for two product ids
      expect_match(as.character(output$content_hits_plot$html), "height:440px")
      # and Workbench sessions for one
      expect_match(as.character(output$sessions_plot$html), "height:340px")
    })
  })
})

test_that("an empty report shows a message, not an error", {
  env <- source_usage_app()
  empty <- withr::local_tempdir()

  withr::with_envvar(
    c(CHRONICLE_BASE_PATH = empty, CHRONICLE_USAGE_FILE = ""),
    {
      shiny::testServer(env$server, {
        session$setInputs(
          hits_group = "authenticated",
          deployments_metric = "deployments"
        )
        expect_error(
          suppressMessages(output$content_hits),
          class = "shiny.silent.error"
        )
        expect_error(
          suppressMessages(output$sessions),
          class = "shiny.silent.error"
        )
        for (id in c("connect_servers", "workbench_servers")) {
          expect_error(
            suppressMessages(output[[id]]),
            class = "shiny.silent.error"
          )
        }
      })
    }
  )
})

test_that("a report rebuilt from an export flags the export's month, not today's", {
  env <- source_usage_app()
  tables <- usage_export_file()$tables

  as_of <- env$usage_as_of(tables)

  expect_equal(as_of, attr(tables, "as_of"))
  months <- as.Date(c("2026-10-01", "2026-11-01"))
  expect_equal(
    env$usage_month_labels(months, today = as.Date("2026-10-20")),
    c("Oct 2026*", "Nov 2026")
  )
  expect_equal(env$usage_as_of(list()), lubridate::today("UTC"))
})

test_that("groups beyond the palette are folded into Other", {
  env <- source_usage_app()
  n <- length(env$SERIES_COLORS) + 3
  months <- as.Date("2026-11-01")
  data <- dplyr::tibble(
    month = months,
    product_id = rep(c("p1", "p2"), each = n),
    app_mode = rep(sprintf("type%02d", seq_len(n)), 2),
    hits = rep(seq_len(n), 2)
  )

  out <- env$usage_series(data, "hits", months, group = "app_mode")

  groups <- unique(out$app_mode)
  expect_length(groups, length(env$SERIES_COLORS))
  expect_true("Other" %in% groups)
  # the largest types survive and the smallest are folded, in every panel
  expect_true(sprintf("type%02d", n) %in% groups)
  expect_false("type01" %in% groups)
  expect_equal(sum(out$value), sum(data$hits))
  expect_false(anyDuplicated(env$usage_colors(groups)) > 0)
})

test_that("groups within the palette are left alone", {
  env <- source_usage_app()
  months <- as.Date("2026-11-01")
  data <- dplyr::tibble(
    month = months,
    product_id = "p1",
    app_mode = c("shiny", "quarto"),
    hits = c(1, 2)
  )

  out <- env$usage_series(data, "hits", months, group = "app_mode")

  expect_setequal(out$app_mode, c("shiny", "quarto"))
})

test_that("usage_servers_series filters and sorts daily counts by product", {
  env <- source_usage_app()
  data <- dplyr::tibble(
    date = as.Date(c("2026-11-02", "2026-11-01", "2026-11-01")),
    product = c("connect", "connect", "workbench"),
    product_id = c("p2", "p1", "w1"),
    servers_min = c(1, 1, 2),
    servers_max = c(3, 2, 4),
    servers_median = c(2, 1, 3)
  )

  out <- env$usage_servers_series(data, "connect")

  expect_equal(out$product_id, c("p1", "p2"))
  expect_equal(out$servers_max, c(2, 3))
})

test_that("usage_servers_chart draws a band and a median line per id", {
  env <- source_usage_app()
  data <- dplyr::tibble(
    date = rep(as.Date(c("2026-11-01", "2026-11-02")), 2),
    product = "connect",
    product_id = rep(c("p1", "p2"), each = 2),
    servers_min = 1,
    servers_max = c(2, 3, 4, 5),
    servers_median = c(1, 2, 3, 4)
  )
  series <- env$usage_servers_series(data, "connect")

  chart <- plotly::plotly_build(env$usage_servers_chart(series))
  json <- as.character(jsonlite::toJSON(chart$x$data, auto_unbox = TRUE))

  expect_match(json, '"Median"', fixed = TRUE)
  expect_no_match(json, "Distinct hosts", fixed = TRUE)
  expect_no_match(json, '"dash":"dash"', fixed = TRUE)
  expect_match(json, "Min", fixed = TRUE)
  expect_match(json, "Max", fixed = TRUE)
  edges <- Filter(function(t) identical(t$name, "Min to max"), chart$x$data)
  expect_length(edges, 4L)
  expect_true(all(vapply(
    edges,
    function(t) {
      identical(t$line$color, env$BRAND_COLORS$GRAY_BODY) && t$line$width > 0
    },
    logical(1)
  )))
})

test_that("usage_servers_chart spans the x_range it is given", {
  env <- source_usage_app()
  data <- dplyr::tibble(
    date = as.Date(c("2026-06-01", "2026-06-02")),
    product = "connect",
    product_id = "p1",
    servers_min = 1,
    servers_max = 2,
    servers_median = 1
  )
  series <- env$usage_servers_series(data, "connect")
  chart <- plotly::plotly_build(
    env$usage_servers_chart(
      series,
      x_range = as.Date(c("2025-12-01", "2026-11-05"))
    )
  )

  expect_equal(
    unlist(chart$x$layout$xaxis$range),
    c("2025-12-01", "2026-11-05")
  )
  expect_false("tickvals" %in% names(chart$x$layout$xaxis))
})

test_that("usage_servers_chart marks the points of a short series", {
  env <- source_usage_app()
  data <- dplyr::tibble(
    date = as.Date(c("2026-11-01", paste0("2026-11-0", 1:5))),
    product = "connect",
    product_id = c("p1", rep("p2", 5)),
    servers_min = 1,
    servers_max = 2,
    servers_median = 1
  )
  series <- env$usage_servers_series(data, "connect")

  chart <- plotly::plotly_build(env$usage_servers_chart(series))
  modes <- function(name) {
    traces <- Filter(function(t) identical(t$name, name), chart$x$data)
    vapply(traces, function(t) t$mode, "")
  }

  # p1 has a single day, which a line alone does not draw
  expect_equal(modes("Median"), c("lines+markers", "lines"))
  range <- Filter(function(t) identical(t$name, "Min to max"), chart$x$data)[[
    1
  ]]
  expect_equal(as.numeric(stats::na.omit(range$y)), c(1, 2))
  expect_equal(range$x[1], range$x[2])
})

# The servers cards only render when there is heartbeat data for the product

servers_rows <- function(products) {
  dplyr::tibble(
    date = as.Date("2026-11-01"),
    product = products,
    product_id = "p1",
    servers_min = 1,
    servers_max = 2,
    servers_median = 1
  )
}

test_that("a one-day export uses the full UTC day for the server chart", {
  env <- source_usage_app()
  day <- as.Date("2026-11-01")
  tables <- usage_empty_tables(rep(day, 2))
  tables$servers <- servers_rows("connect")
  attr(tables, "as_of") <- day + 1
  file <- withr::local_tempfile(fileext = ".json")
  chronicle_usage_to_json(tables, file)
  withr::local_envvar(c(CHRONICLE_USAGE_FILE = file))
  shiny::testServer(env$server, {
    axis <- jsonlite::fromJSON(output$connect_servers)$x$layout$xaxis
    expect_equal(axis$range, c("2026-11-01", "2026-11-02"))
    expect_equal(axis$tickvals, "2026-11-01")
  })
})

test_that("daily server dates supply missing month bounds in an export", {
  env <- source_usage_app()
  tables <- usage_empty_tables()
  tables$servers <- servers_rows(c("connect", "connect"))
  tables$servers$date <- as.Date(c("2026-09-30", "2026-11-03"))
  attr(tables, "as_of") <- as.Date("2026-11-04")
  file <- withr::local_tempfile(fileext = ".json")
  chronicle_usage_to_json(tables, file)
  withr::local_envvar(c(CHRONICLE_USAGE_FILE = file))
  shiny::testServer(env$server, {
    expect_equal(months(), as.Date(c("2026-09-01", "2026-10-01", "2026-11-01")))
    axis <- jsonlite::fromJSON(output$connect_servers)$x$layout$xaxis
    expect_equal(axis$range, c("2026-09-01", "2026-11-04"))
  })
})

test_that("each product panel has its own horizontal heading", {
  env <- source_usage_app()
  ids <- c("(unspecified)", "78e6386b-9837-4a86-995a-b6cbdcf71fa8")
  data <- servers_rows(rep("connect", length(ids)))
  data$product_id <- ids
  layout <- plotly::plotly_build(env$usage_servers_chart(data))$x$layout
  headings <- layout$annotations
  expect_equal(vapply(headings, function(a) a$text, ""), ids)
  expect_equal(
    vapply(headings, function(a) a$y, 0),
    c(layout$yaxis$domain[2], layout$yaxis2$domain[2])
  )
  expect_true(all(vapply(
    headings,
    function(a) is.null(a$textangle) || a$textangle == 0,
    logical(1)
  )))
})

test_that("a dozen server panels each retain room for their daily series", {
  env <- source_usage_app()
  series <- servers_rows("connect")[rep(1, 12), ]
  series$product_id <- paste0("p", seq_len(nrow(series)))
  chart <- plotly::plotly_build(env$usage_servers_chart(series))
  axes <- chart$x$layout[grep("^yaxis[0-9]*$", names(chart$x$layout))]
  expect_length(axes, 12)
  fractions <- vapply(
    axes,
    function(axis) diff(unlist(axis$domain)),
    numeric(1)
  )
  expect_gt(min(fractions) * env$usage_panel_height(series), 150)
})

# Export the fixture with its servers table replaced, and return the file
usage_export_file_with_servers <- function(servers, frame = parent.frame()) {
  tables <- usage_export_file(frame)$tables
  tables$servers <- servers
  file <- withr::local_tempfile(fileext = ".json", .local_envir = frame)
  chronicle_usage_to_json(tables, file)
  file
}

test_that("a server series with only recorded outage days is plotted", {
  env <- source_usage_app()
  servers <- servers_rows("connect")
  servers$servers_min <- servers$servers_max <- servers$servers_median <- 0
  file <- usage_export_file_with_servers(servers)
  withr::local_envvar(c(CHRONICLE_USAGE_FILE = file))
  shiny::testServer(env$server, {
    expect_no_error(output$connect_servers)
  })
})

test_that("usage_has_servers is TRUE only for products with servers rows", {
  env <- source_usage_app()
  tables <- list(servers = servers_rows("connect"))

  expect_true(env$usage_has_servers(tables, "connect"))
  expect_false(env$usage_has_servers(tables, "workbench"))
  expect_false(env$usage_has_servers(
    list(servers = servers_rows("connect")[0, ]),
    "connect"
  ))
  expect_false(env$usage_has_servers(list(), "connect"))
  expect_false(env$usage_has_servers(list(servers = NULL), "connect"))
})

test_that("usage_download_caption mentions servers only when there are some", {
  env <- source_usage_app()

  expect_equal(
    env$usage_download_caption(list(servers = servers_rows("workbench"))),
    "Monthly counts and daily server counts only, with no user or content details."
  )
  expect_equal(
    env$usage_download_caption(list()),
    "Monthly counts only, with no user or content details."
  )
})

test_that("both servers cards render when both products have heartbeats", {
  env <- source_usage_app()
  exported <- usage_export_file()

  withr::with_envvar(c(CHRONICLE_USAGE_FILE = exported$file), {
    shiny::testServer(env$server, {
      expect_match(
        as.character(output$connect_servers_card$html),
        "connect_servers_plot"
      )
      expect_match(
        as.character(output$workbench_servers_card$html),
        "workbench_servers_plot"
      )
    })
  })
})

test_that("no servers cards render without heartbeat data", {
  env <- source_usage_app()
  file <- usage_export_file_with_servers(servers_rows("connect")[0, ])

  withr::with_envvar(c(CHRONICLE_USAGE_FILE = file), {
    shiny::testServer(env$server, {
      expect_null(output$connect_servers_card)
      expect_null(output$workbench_servers_card)
    })
  })
})

test_that("only the product with heartbeats gets a servers card", {
  env <- source_usage_app()
  file <- usage_export_file_with_servers(servers_rows("connect"))

  withr::with_envvar(c(CHRONICLE_USAGE_FILE = file), {
    shiny::testServer(env$server, {
      expect_match(
        as.character(output$connect_servers_card$html),
        "connect_servers_plot"
      )
      expect_null(output$workbench_servers_card)
    })
  })
})
