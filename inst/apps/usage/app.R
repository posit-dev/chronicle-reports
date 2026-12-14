# Posit Usage Report
# Monthly usage over the last 12 months for each licensed product, showing
# active users, content hits, content deployments and sessions started.
#
# The report draws from a list of small monthly tables. By default they are
# built from Chronicle data at CHRONICLE_BASE_PATH. To rebuild the report from a
# file previously exported with the Download button, set CHRONICLE_USAGE_FILE.

library(shiny)
library(bslib)
library(chronicle.reports)
library(rlang)

# Common application configuration
APP_CONFIG <- list(
  # Default Chronicle data path
  DEFAULT_BASE_PATH = "/var/lib/posit-chronicle/data"
)

# Posit brand values. They mirror www/posit-tokens.css, for the two places that
# cannot read its CSS variables: the Sass theme and the plotly charts.
BRAND_COLORS <- list(
  BLUE = "#447099", # --posit-blue
  GRAY = "#404041", # --posit-gray, headlines and primary text
  GRAY_BODY = "#717171", # --gray-300, body and caption text
  DIVIDER = "#E2E8EE" # --divider
)

BRAND_FONTS <- list(
  SANS = c("Open Sans", "system-ui", "Helvetica", "Arial", "sans-serif"),
  MONO = c("Source Code Pro", "ui-monospace", "Menlo", "Consolas", "monospace")
)

# Series colors for charts, all from the brand palette: Posit Blue, then the
# illustration colors (green, burgundy, teal), then gray and two dark steps.
# Posit Orange comes last, so it only appears on the busiest charts. Each color
# is at least 3:1 against the white chart background.
SERIES_COLORS <- c(
  "#447099", # --posit-blue
  "#72994E", # --green
  "#9A4665", # --burgundy
  "#419599", # --teal
  "#717171", # --gray-300
  "#22384C", # --blue-500
  "#763218", # --orange-dark-2
  "#EE6331" # --posit-orange
)

# Name of the series that holds the groups folded away to limit the colors
USAGE_OTHER_GROUP <- "Other"

# Product id the data layer gives usage recorded without one
# (USAGE_UNSPECIFIED_PRODUCT in R/usage_data.R, which is not exported)
UNSPECIFIED_PRODUCT <- "(unspecified)"

NO_DATA_MESSAGE <- "No data in the last 12 months."

# Height of one product's panel in a stacked-bar chart, in pixels
PANEL_HEIGHT <- 220

# ==============================================
# Data loading
# ==============================================

# Returns the list of monthly tables the report draws from.
load_usage_tables <- function() {
  usage_file <- Sys.getenv("CHRONICLE_USAGE_FILE", "")
  if (nzchar(usage_file)) {
    return(chronicle_usage_from_json(usage_file))
  }

  base_path <- Sys.getenv("CHRONICLE_BASE_PATH", APP_CONFIG$DEFAULT_BASE_PATH)
  chronicle_usage_data(base_path)
}

# ==============================================
# Chart data helpers
# ==============================================

# First day of each month in the reporting window.
usage_window_months <- function(tables) {
  window <- attr(tables, "window")
  if (is.null(window)) {
    dates <- do.call(
      c,
      lapply(tables, function(tbl) {
        if ("month" %in% names(tbl)) tbl$month else tbl$date
      })
    )
    dates <- dates[!is.na(dates)]
    if (length(dates) == 0L) {
      return(as.Date(character()))
    }
    window <- lubridate::floor_date(range(dates), "month")
  }
  seq(window[1], window[2], by = "month")
}

# Keep the `max_groups - 1` groups with the largest total `value` and fold the
# rest into "Other", so that no two series in a chart share a color. Groups are
# ranked across all product ids, so every panel folds the same way.
usage_fold_groups <- function(
  data,
  value,
  group,
  max_groups = length(SERIES_COLORS)
) {
  totals <- tapply(data[[value]], data[[group]], sum)
  if (length(totals) <= max_groups) {
    return(data)
  }
  keep <- names(sort(totals, decreasing = TRUE))[seq_len(max_groups - 1)]
  data[[group]] <- ifelse(
    data[[group]] %in% keep,
    data[[group]],
    USAGE_OTHER_GROUP
  )
  data
}

# Sum `value` per month and product id (and per `group`, if given), with a zero
# for every month, so that empty months still appear on the chart. Every product
# id gets every group, so that each product's panel has the same series.
usage_series <- function(data, value, months, group = NULL) {
  by <- c("month", "product_id", group)
  if (!is.null(group) && nrow(data) > 0) {
    data <- usage_fold_groups(data, value, group)
  }

  totals <- data |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(value = sum(.data[[value]]), .groups = "drop")

  levels <- list(
    month = months,
    product_id = sort(unique(data$product_id))
  )
  if (!is.null(group)) {
    levels[[group]] <- sort(unique(data[[group]]))
  }

  do.call(expand.grid, c(levels, stringsAsFactors = FALSE)) |>
    dplyr::left_join(totals, by = by) |>
    dplyr::mutate(value = dplyr::coalesce(.data$value, 0)) |>
    dplyr::arrange(.data$product_id, .data$month) |>
    dplyr::as_tibble()
}

# One product's observed daily server counts, including zero-count outages.
usage_servers_series <- function(data, product) {
  data[data$product == product, ] |>
    dplyr::arrange(.data$product_id, .data$date)
}

# TRUE when there is anything other than zeros to draw.
usage_has_data <- function(series) {
  nrow(series) > 0 && any(series$value > 0)
}

# TRUE when the servers table has heartbeat data for the product. The servers
# cards render only then.
usage_has_servers <- function(tables, product) {
  !is.null(tables$servers) && any(tables$servers$product == product)
}

# The note under the download button, which only mentions daily server counts
# when the export has them.
usage_download_caption <- function(tables) {
  has_servers <- usage_has_servers(tables, "connect") ||
    usage_has_servers(tables, "workbench")
  paste0(
    if (has_servers) {
      "Monthly counts and daily server counts only"
    } else {
      "Monthly counts only"
    },
    ", with no user or content details."
  )
}

# The date the report's data runs up to. A report rebuilt from an export uses
# the export's date, not the viewer's clock.
usage_as_of <- function(tables) {
  attr(tables, "as_of") %||% lubridate::today("UTC")
}

# Axis labels, flagging the month containing `today` because it is still in
# progress.
usage_month_labels <- function(months, today = lubridate::today("UTC")) {
  labels <- format(months, "%b %Y")
  partial <- months == as.Date(format(today, "%Y-%m-01"))
  ifelse(partial, paste0(labels, "*"), labels)
}

# A color for each name, in order. Names are sorted first, so a name keeps its
# color however the chart is filtered.
usage_colors <- function(names) {
  names <- sort(unique(names))
  colors <- rep_len(SERIES_COLORS, length(names))
  stats::setNames(colors, names)
}

# Pixel height of a chart with one panel per product id.
usage_panel_height <- function(series, minimum = 340) {
  max(minimum, length(unique(series$product_id)) * PANEL_HEIGHT)
}

# ==============================================
# Chart helpers
# ==============================================

# Chart type in Open Sans and Posit Gray, with hairline grid lines. Labels stay
# gray whatever color their series is.
usage_brand_layout <- function(p) {
  font <- list(
    family = paste(BRAND_FONTS$SANS, collapse = ", "),
    color = BRAND_COLORS$GRAY
  )
  axis <- list(
    gridcolor = BRAND_COLORS$DIVIDER,
    zerolinecolor = BRAND_COLORS$DIVIDER,
    linecolor = BRAND_COLORS$DIVIDER
  )
  plotly::layout(
    p,
    font = font,
    hoverlabel = list(font = list(family = font$family)),
    xaxis = axis,
    yaxis = axis
  )
}

usage_axis_layout <- function(p, labels, y_title) {
  plotly::layout(
    usage_brand_layout(p),
    xaxis = list(
      title = "",
      categoryorder = "array",
      categoryarray = labels,
      fixedrange = TRUE
    ),
    yaxis = list(title = y_title, rangemode = "tozero", fixedrange = TRUE),
    legend = list(orientation = "h", y = -0.15)
  ) |>
    plotly::config(displayModeBar = FALSE)
}

# One line per product id.
usage_line_chart <- function(
  series,
  months,
  y_title = NULL,
  today = lubridate::today("UTC")
) {
  series$label <- usage_month_labels(series$month, today)

  plotly::plot_ly(
    series,
    x = ~label,
    y = ~value,
    color = ~product_id,
    colors = usage_colors(series$product_id),
    type = "scatter",
    mode = "lines+markers",
    hovertemplate = "%{x}: %{y:,}<extra>%{fullData.name}</extra>"
  ) |>
    usage_axis_layout(usage_month_labels(months, today), y_title %||% "")
}

# Place the product ID above each panel. An unspecified ID is useful only
# when there are other IDs to distinguish it from.
usage_product_panels <- function(panels, product_ids) {
  if (!identical(as.character(product_ids), UNSPECIFIED_PRODUCT)) {
    panels <- Map(
      function(panel, id) {
        plotly::add_annotations(
          panel,
          text = htmltools::htmlEscape(id),
          x = 0.5,
          y = 1,
          xref = "paper",
          yref = "paper",
          yanchor = "bottom",
          showarrow = FALSE,
          inherit = FALSE
        )
      },
      panels,
      product_ids
    )
  }

  plotly::subplot(
    panels,
    nrows = length(panels),
    shareX = TRUE,
    titleY = TRUE,
    margin = 0.10 / length(panels)
  ) |>
    usage_brand_layout() |>
    plotly::layout(
      margin = list(l = 58, r = 58, t = 32),
      legend = list(orientation = "h", y = -0.15)
    )
}

# One panel per product id, each a stacked bar chart split by `group`.
usage_stacked_chart <- function(
  series,
  months,
  group,
  y_title = NULL,
  today = lubridate::today("UTC")
) {
  series$label <- usage_month_labels(series$month, today)
  colors <- usage_colors(series[[group]])
  product_ids <- sort(unique(series$product_id))

  panels <- lapply(seq_along(product_ids), function(i) {
    panel <- series[series$product_id == product_ids[i], ]
    plotly::plot_ly(
      panel,
      x = ~label,
      y = ~value,
      color = panel[[group]],
      colors = colors,
      legendgroup = panel[[group]],
      showlegend = i == 1,
      type = "bar",
      hovertemplate = "%{x}: %{y:,}<extra>%{fullData.name}</extra>"
    ) |>
      usage_axis_layout(usage_month_labels(months, today), y_title %||% "")
  })

  usage_product_panels(panels, product_ids) |>
    plotly::layout(barmode = "stack")
}

# One panel per product id: the daily range of servers running as a band, the
# median as a line. Unlike the monthly charts the x-axis is a real date axis.
# `x_range` (two Dates) fixes the axis to the reporting window, so it spans the
# same months as the other charts even where the series starts late or ends
# early.
usage_servers_chart <- function(
  series,
  y_title = "Servers running",
  x_range = NULL
) {
  dates <- as.Date(x_range)
  xaxis <- list(title = "", type = "date", fixedrange = TRUE)
  if (length(dates) == 2L && !anyNA(dates)) {
    # With identical bounds Plotly zooms in to milliseconds around midnight.
    if (dates[1] == dates[2]) {
      dates[2] <- dates[1] + 1
      xaxis$tickvals <- as.character(dates[1])
    }
    xaxis$range <- as.character(dates)
  }
  product_ids <- sort(unique(series$product_id))
  band_color <- grDevices::adjustcolor(BRAND_COLORS$BLUE, alpha.f = 0.2)
  band_edge <- list(color = "transparent", width = 0)

  panels <- lapply(seq_along(product_ids), function(i) {
    panel <- series[series$product_id == product_ids[i], ]
    panel$hover <- paste0(
      format(panel$date, "%b %d, %Y"),
      "<br>Min: ",
      panel$servers_min,
      "<br>Max: ",
      panel$servers_max,
      "<br>Median: ",
      panel$servers_median
    )
    # A line alone draws nothing for a single day, so mark short series
    markers <- nrow(panel) < 3
    mode <- if (markers) "lines+markers" else "lines"

    plot <- plotly::plot_ly(
      panel,
      x = ~date,
      legendgroup = "band",
      hoverinfo = "text",
      text = ~hover
    )
    if (nrow(panel) == 1L) {
      plot <- plotly::add_segments(
        plot,
        xend = ~date,
        y = ~servers_min,
        yend = ~servers_max,
        name = "Min to max",
        showlegend = i == 1,
        line = list(color = BRAND_COLORS$GRAY_BODY, width = 3)
      )
    } else {
      plot <- plot |>
        plotly::add_lines(
          y = ~servers_max,
          name = "Min to max",
          legendgroup = "band",
          showlegend = FALSE,
          line = band_edge
        ) |>
        plotly::add_lines(
          y = ~servers_min,
          name = "Min to max",
          legendgroup = "band",
          showlegend = i == 1,
          fill = "tonexty",
          fillcolor = band_color,
          line = band_edge
        )
    }
    plot |>
      plotly::add_trace(
        type = "scatter",
        mode = mode,
        y = ~servers_median,
        name = "Median",
        legendgroup = "median",
        showlegend = i == 1,
        line = list(color = BRAND_COLORS$BLUE),
        marker = if (markers) list(color = BRAND_COLORS$BLUE)
      ) |>
      usage_brand_layout() |>
      plotly::layout(
        xaxis = xaxis,
        yaxis = list(
          title = y_title,
          rangemode = "tozero",
          fixedrange = TRUE
        )
      ) |>
      plotly::config(displayModeBar = FALSE)
  })

  usage_product_panels(panels, product_ids)
}

# ==============================================
# UI
# ==============================================

# A chart in a card. The plot is rendered through a UI output so that the
# height can follow the number of product ids.
chart_card <- function(title, output_id, controls = NULL, caption = NULL) {
  bslib::card(
    bslib::card_header(title),
    controls,
    if (!is.null(caption)) p(class = "text-muted small mb-0", caption),
    shinycssloaders::withSpinner(
      uiOutput(paste0(output_id, "_plot")),
      color = BRAND_COLORS$BLUE
    ),
    full_screen = TRUE,
    fill = FALSE
  )
}

SERVERS_CAPTION <- paste(
  "The band shows the daily range of server counts across five-minute",
  "windows. The line shows the median. For a single day, a vertical bar",
  "shows the range. The chart excludes the report date."
)

# The container for a plot, `height` pixels tall
plot_container <- function(output_id, height) {
  plotly::plotlyOutput(output_id, height = paste0(height, "px"))
}

# The Bootstrap theme in Posit brand values. The fonts are served from www/ by
# posit-tokens.css, so nothing is fetched from the web.
usage_theme <- function() {
  bslib::bs_theme(
    version = 5,
    primary = BRAND_COLORS$BLUE,
    secondary = BRAND_COLORS$GRAY_BODY,
    base_font = do.call(bslib::font_collection, as.list(BRAND_FONTS$SANS)),
    heading_font = do.call(bslib::font_collection, as.list(BRAND_FONTS$SANS)),
    code_font = do.call(bslib::font_collection, as.list(BRAND_FONTS$MONO)),
    "body-color" = BRAND_COLORS$GRAY,
    "headings-color" = BRAND_COLORS$GRAY,
    "headings-font-weight" = 300,
    "link-color" = BRAND_COLORS$BLUE
  )
}

ui <- bslib::page_fluid(
  theme = usage_theme(),
  title = "Posit usage report",
  lang = "en",
  tags$head(
    tags$link(rel = "stylesheet", href = "posit-tokens.css"),
    tags$link(rel = "stylesheet", href = "usage.css")
  ),
  img(
    src = "posit-horiz-full-color.png",
    alt = "Posit",
    class = "usage-logo"
  ),
  div(
    class = "d-flex justify-content-between align-items-start flex-wrap gap-3 mb-3",
    div(
      h1("Posit usage report", class = "usage-title"),
      p(
        class = "usage-intro text-muted mb-0",
        "Monthly usage for each licensed product. Each product ID is one series. ",
        "Counts are calendar months, and * marks the month still in progress."
      )
    ),
    div(
      downloadButton(
        "download_data",
        "Download data (JSON)",
        class = "btn-primary"
      ),
      uiOutput("download_caption")
    )
  ),
  # Cards are stacked full width: their heights follow the number of product
  # IDs, so cards placed side by side would not line up.
  h2("Posit Connect", class = "usage-section"),
  chart_card("Active users", "connect_active_users"),
  chart_card(
    "Content hits",
    "content_hits",
    controls = radioButtons(
      "hits_group",
      NULL,
      choices = c(
        "Authenticated vs anonymous" = "authenticated",
        "Content type" = "app_mode"
      ),
      inline = TRUE
    )
  ),
  chart_card(
    "Content deployments",
    "content_deployments",
    controls = radioButtons(
      "deployments_metric",
      NULL,
      choices = c(
        "All deployments, including redeploys" = "deployments",
        "Unique content items deployed" = "unique_content"
      ),
      inline = TRUE
    )
  ),
  uiOutput("connect_servers_card"),
  h2("Posit Workbench", class = "usage-section"),
  chart_card("Active users", "workbench_active_users"),
  chart_card("Sessions started", "sessions"),
  uiOutput("workbench_servers_card")
)

# ==============================================
# Server
# ==============================================

server <- function(input, output, session) {
  tables <- reactive(load_usage_tables())
  months <- reactive(usage_window_months(tables()))
  today <- reactive(usage_as_of(tables()))

  # Define a chart and its sized container. `series_fn` returns the chart data,
  # and `chart_fn(series)` draws it. Both are re-run when their inputs change.
  define_chart <- function(
    output_id,
    series_fn,
    chart_fn,
    stacked,
    has_data = usage_has_data
  ) {
    series <- reactive(series_fn())

    output[[paste0(output_id, "_plot")]] <- renderUI({
      height <- if (stacked) usage_panel_height(series()) else 340
      plot_container(output_id, height)
    })

    output[[output_id]] <- plotly::renderPlotly({
      validate(need(has_data(series()), NO_DATA_MESSAGE))
      chart_fn(series())
    })
  }

  active_users_series <- function(product) {
    function() {
      data <- tables()$active_users
      usage_series(data[data$product == product, ], "users", months())
    }
  }

  define_chart(
    "connect_active_users",
    active_users_series("connect"),
    function(series) {
      usage_line_chart(series, months(), "Active users", today())
    },
    stacked = FALSE
  )

  define_chart(
    "workbench_active_users",
    active_users_series("workbench"),
    function(series) {
      usage_line_chart(series, months(), "Active users", today())
    },
    stacked = FALSE
  )

  hits_group <- reactive(input$hits_group %||% "authenticated")
  define_chart(
    "content_hits",
    function() {
      data <- tables()$content_hits
      data$authenticated <- ifelse(
        data$authenticated,
        "Authenticated",
        "Anonymous"
      )
      usage_series(data, "hits", months(), group = hits_group())
    },
    function(series) {
      usage_stacked_chart(series, months(), hits_group(), "Hits", today())
    },
    stacked = TRUE
  )

  deployments_metric <- reactive(input$deployments_metric %||% "deployments")
  define_chart(
    "content_deployments",
    function() {
      usage_series(
        tables()$content_deployments,
        deployments_metric(),
        months(),
        group = "app_mode"
      )
    },
    function(series) {
      y_title <- if (deployments_metric() == "deployments") {
        "Deployments"
      } else {
        "Content items"
      }
      usage_stacked_chart(series, months(), "app_mode", y_title, today())
    },
    stacked = TRUE
  )

  define_chart(
    "sessions",
    function() {
      usage_series(
        tables()$sessions,
        "sessions",
        months(),
        group = "session_type"
      )
    },
    function(series) {
      usage_stacked_chart(
        series,
        months(),
        "session_type",
        "Sessions started",
        today()
      )
    },
    stacked = TRUE
  )

  for (product in c("connect", "workbench")) {
    local({
      product <- product
      output[[paste0(product, "_servers_card")]] <- renderUI({
        if (usage_has_servers(tables(), product)) {
          chart_card(
            "Servers running",
            paste0(product, "_servers"),
            caption = SERVERS_CAPTION
          )
        }
      })
      define_chart(
        paste0(product, "_servers"),
        function() usage_servers_series(tables()$servers, product),
        function(series) {
          usage_servers_chart(series, x_range = c(months()[1], today() - 1))
        },
        stacked = TRUE,
        has_data = function(series) nrow(series) > 0
      )
    })
  }

  output$download_caption <- renderUI({
    p(
      class = "text-muted small mt-1 mb-0",
      usage_download_caption(tables())
    )
  })

  # The export is the same list of tables the charts draw from.
  output$download_data <- downloadHandler(
    filename = function() {
      paste0("chronicle-usage-", format(today(), "%Y-%m-%d"), ".json")
    },
    content = function(file) chronicle_usage_to_json(tables(), file),
    contentType = "application/json"
  )
}

shinyApp(ui, server)
