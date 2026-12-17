# Data access for the usage report.
#
# Everything the usage report draws is produced by `chronicle_usage_data()`
# as a plain list of small monthly data frames. The report only ever consumes
# that list, so it does not depend on how the data was read. To support another
# storage backend, provide a function that returns the same list (see
# `chronicle_usage_from_json()` for a second producer).
#
# Counts are calendar-month counts, except for the daily `servers` table, and
# are always keyed by `product_id`, which ties the usage back to the license it
# was collected for. The monthly tables are computed by the shared SQL in
# `inst/usage/sql/` (see `R/usage_sql.R`), which also writes these labels as
# literals. `servers` is still computed in R (see `R/usage_servers.R`).

USAGE_UNSPECIFIED_PRODUCT <- "(unspecified)"
USAGE_UNKNOWN_APP_MODE <- "unknown"
USAGE_TABLE_NAMES <- c(
  "active_users",
  "content_hits",
  "content_deployments",
  "sessions",
  "servers"
)

#' First day of the month containing each date
#' @noRd
usage_month <- function(x) {
  if (inherits(x, "POSIXt")) {
    as.Date(format(x, "%Y-%m-01", tz = "UTC"))
  } else {
    as.Date(format(x, "%Y-%m-01"))
  }
}

#' First and last month of the reporting window
#'
#' The window is `months` calendar months ending with the month of `today`.
#' @return Length-2 Date vector, the first day of the first and last month
#' @noRd
usage_window <- function(months, today) {
  last <- usage_month(today)
  first <- seq(last, by = "-1 month", length.out = months)[months]
  c(first, last)
}

#' @noRd
usage_label_product <- function(x) {
  x <- as.character(x)
  ifelse(is.na(x) | x == "", USAGE_UNSPECIFIED_PRODUCT, x)
}

#' Empty versions of the five report tables
#' @noRd
usage_empty_tables <- function(window = NULL) {
  tables <- list(
    active_users = dplyr::tibble(
      month = as.Date(character()),
      product = character(),
      product_id = character(),
      users = numeric()
    ),
    content_hits = dplyr::tibble(
      month = as.Date(character()),
      product_id = character(),
      app_mode = character(),
      authenticated = logical(),
      hits = numeric()
    ),
    content_deployments = dplyr::tibble(
      month = as.Date(character()),
      product_id = character(),
      app_mode = character(),
      deployments = numeric(),
      unique_content = numeric()
    ),
    sessions = dplyr::tibble(
      month = as.Date(character()),
      product_id = character(),
      session_type = character(),
      sessions = numeric()
    ),
    servers = dplyr::tibble(
      date = as.Date(character()),
      product = character(),
      product_id = character(),
      servers_min = numeric(),
      servers_max = numeric(),
      servers_median = numeric()
    )
  )
  attr(tables, "window") <- window
  tables
}

#' Add constant columns that older datasets may not have
#' @noRd
usage_with_defaults <- function(ds, defaults) {
  for (col in setdiff(names(defaults), names(ds))) {
    ds <- dplyr::mutate(ds, !!!stats::setNames(list(defaults[[col]]), col))
  }
  ds
}

#' Load monthly usage data
#'
#' Builds the monthly usage counts behind the usage report from Chronicle
#' curated and daily data. Every table is grouped by `product_id`, which ties
#' the usage back to the license it was collected for; usage recorded without a
#' product id is reported under `"(unspecified)"`.
#'
#' @section Stability:
#' This function is experimental. Tables and columns may be added or changed in
#' later versions as new metrics are included in the usage report.
#'
#' The result is the single input the usage report needs, and can be written
#' to a small file with [chronicle_usage_to_json()].
#'
#' Definitions, all per calendar month:
#' - **Active users**: distinct user ids with at least one authenticated Connect
#'   content hit, or at least one started Workbench session.
#' - **Content hits**: hits by authenticated and anonymous visitors. Hits with a
#'   missing or empty user id are anonymous.
#' - **Content deployments**: Connect publish events, so redeploying an item
#'   counts each time. `unique_content` counts each item once.
#' - **Sessions**: started Workbench sessions by IDE (`session_type`).
#' - **Servers running**: daily, not monthly. Time is cut into 5-minute UTC
#'   windows and a host is running in a window if it sent a heartbeat in that
#'   window or the previous one. `servers_min`, `servers_max` and
#'   `servers_median` are taken over up to 288 windows of the day (fewer on a
#'   product ID's first day and on the last day with heartbeats). Days run
#'   through the day before `today`, or through the last day with heartbeats if
#'   that is earlier; `date` is a UTC day. A product ID has rows only from its
#'   first to its last heartbeat, so one that stops reporting (an old license)
#'   has none afterwards; a gap in between reads as 0.
#'
#' @param base_path Base path to Chronicle data directory
#' @param months Number of calendar months to include, ending with the month
#'   that contains `today`. The current month is therefore usually partial.
#' @param today The date the window ends on. Defaults to the current date.
#'
#' @return A list of five tibbles: `active_users` (`month`, `product`,
#'   `product_id`, `users`), `content_hits` (`month`, `product_id`, `app_mode`,
#'   `authenticated`, `hits`), `content_deployments` (`month`, `product_id`,
#'   `app_mode`, `deployments`, `unique_content`), `sessions` (`month`,
#'   `product_id`, `session_type`, `sessions`) and `servers` (`date`, `product`,
#'   `product_id`, `servers_min`, `servers_max`, `servers_median`).
#'   `month` is the first day of the month and `date` a day.
#'   The reporting window is stored in the `"window"` attribute and the date it
#'   was built for in the `"as_of"` attribute.
#'   A dataset that is not available yields an empty table.
#' @keywords internal
#' @export
#'
#' @examples
#' \dontrun{
#' tables <- chronicle_usage_data("/var/lib/posit-chronicle/data")
#' tables$active_users
#' }
chronicle_usage_data <- function(
  base_path = Sys.getenv("CHRONICLE_BASE_PATH", APP_CONFIG$DEFAULT_BASE_PATH),
  months = 12,
  today = Sys.Date()
) {
  window <- usage_window(months, today)
  tables <- usage_query_tables(base_path, window)

  servers <- dplyr::bind_rows(
    usage_read_heartbeats("connect", base_path, window, today),
    usage_read_heartbeats("workbench", base_path, window, today)
  )
  keep <- servers$date >= window[1] & servers$date <= as.Date(today) - 1
  tables$servers <- servers[keep, ] |>
    dplyr::arrange(dplyr::across(dplyr::everything()))

  attr(tables, "window") <- window
  attr(tables, "as_of") <- as.Date(today)
  tables
}
