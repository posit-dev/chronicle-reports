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
# was collected for.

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
  x[is.na(x) | x == ""] <- USAGE_UNSPECIFIED_PRODUCT
  x
}

#' @noRd
usage_label_app_mode <- function(x) {
  x <- as.character(x)
  x[is.na(x) | x == ""] <- USAGE_UNKNOWN_APP_MODE
  x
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

#' Read optional text columns across Parquet schema versions
#' @noRd
usage_optional_strings <- function(ds, columns) {
  missing <- setdiff(columns, names(ds))
  if (!length(missing)) {
    return(ds)
  }
  # Arrow infers the schema from the first file. Request known optional fields
  # so later files retain their values and older files supply nulls.
  schema <- ds$schema
  for (col in missing) {
    schema <- schema$AddField(length(schema), arrow::field(col, arrow::utf8()))
  }
  ds$WithSchema(schema)
}

#' Count distinct users per month and product
#' @param users Data frame with `date`, `product_id` and `user_guid`
#' @noRd
usage_monthly_users <- function(users, product) {
  if (nrow(users) == 0) {
    return(usage_empty_tables()$active_users)
  }
  users |>
    dplyr::mutate(
      month = usage_month(.data$date),
      product_id = usage_label_product(.data$product_id)
    ) |>
    dplyr::distinct(.data$month, .data$product_id, .data$user_guid) |>
    dplyr::count(.data$month, .data$product_id, name = "users") |>
    dplyr::mutate(product = product, users = as.numeric(.data$users)) |>
    dplyr::select("month", "product", "product_id", "users")
}

#' Connect content hits and active users from the curated per-user hits
#' @return list(active_users, content_hits)
#' @noRd
usage_read_connect_hits <- function(ds, dates) {
  empty <- usage_empty_tables()
  if (is.null(ds)) {
    return(list(
      active_users = empty$active_users,
      content_hits = empty$content_hits
    ))
  }

  ds <- ds |>
    usage_optional_strings(c("product_id", "app_mode")) |>
    dplyr::filter(.data$date >= !!dates[1], .data$date <= !!dates[2]) |>
    dplyr::mutate(
      authenticated = !is.na(.data$user_guid) & .data$user_guid != ""
    )

  hits <- ds |>
    dplyr::group_by(
      .data$date,
      .data$product_id,
      .data$app_mode,
      .data$authenticated
    ) |>
    dplyr::summarise(hits = sum(.data$hits, na.rm = TRUE)) |>
    dplyr::collect()

  users <- ds |>
    dplyr::filter(.data$authenticated) |>
    dplyr::distinct(.data$date, .data$product_id, .data$user_guid) |>
    dplyr::collect()

  hits <- hits |>
    dplyr::mutate(
      month = usage_month(.data$date),
      product_id = usage_label_product(.data$product_id),
      app_mode = usage_label_app_mode(.data$app_mode)
    ) |>
    dplyr::group_by(
      .data$month,
      .data$product_id,
      .data$app_mode,
      .data$authenticated
    ) |>
    dplyr::summarise(hits = as.numeric(sum(.data$hits)), .groups = "drop")

  list(
    active_users = usage_monthly_users(users, "connect"),
    content_hits = dplyr::as_tibble(hits)
  )
}

#' Open an optional usage dataset, or return NULL when it has no input files
#' @noRd
usage_open_dataset <- function(metric, base_path, raw = FALSE) {
  if (raw) {
    path <- chronicle_path(base_path, metric, "daily")
    if (!chronicle_dataset_exists(path)) {
      message("Chronicle dataset '", metric, "' not found at ", path)
      return(NULL)
    }
    dataset <- chronicle_raw_data(metric, base_path)
  } else {
    dataset <- chronicle_data(metric, base_path)
  }

  # Retention can leave the partition directories in place after deleting
  # their last file. Use Arrow's discovered files so read errors propagate.
  if (!is.null(dataset) && length(dataset$files) == 0L) {
    message("No Parquet files remain for Chronicle dataset '", metric, "'.")
    return(NULL)
  }
  dataset
}

#' Connect deployments from raw publish events, typed by the latest snapshot
#' @noRd
usage_read_connect_deployments <- function(published, base_path, dates) {
  empty <- usage_empty_tables()$content_deployments
  if (is.null(published)) {
    return(empty)
  }

  since <- as.POSIXct(dates[1], tz = "UTC")
  until <- as.POSIXct(dates[2] + 1, tz = "UTC")
  year_since <- as.integer(format(dates[1], "%Y"))

  published <- published |>
    usage_optional_strings("product_id") |>
    dplyr::filter(
      .data$Year >= !!year_since,
      .data$timestamp >= !!since,
      .data$timestamp < !!until
    ) |>
    dplyr::select("timestamp", "product_id", "content_guid") |>
    dplyr::collect() |>
    dplyr::mutate(product_id = usage_label_product(.data$product_id))
  if (nrow(published) == 0) {
    return(empty)
  }

  # A content item's type can change, so use its most recent snapshot. Content
  # that is in no snapshot (for example, since deleted) has an unknown type.
  types <- usage_open_dataset("connect_contents", base_path, raw = TRUE)
  latest <- if (is.null(types)) {
    dplyr::tibble(
      product_id = character(),
      content_guid = character(),
      app_mode = character()
    )
  } else {
    types |>
      usage_optional_strings(c("product_id", "app_mode")) |>
      dplyr::filter(
        .data$Year >= !!year_since,
        .data$timestamp >= !!since,
        .data$timestamp < !!until,
        # Only read snapshot rows for content that was published in the window
        .data$guid %in% !!unique(published$content_guid)
      ) |>
      dplyr::select("timestamp", "product_id", "guid", "app_mode") |>
      dplyr::collect() |>
      dplyr::mutate(product_id = usage_label_product(.data$product_id)) |>
      dplyr::group_by(.data$product_id, .data$guid) |>
      dplyr::slice_max(.data$timestamp, n = 1, with_ties = FALSE) |>
      dplyr::ungroup() |>
      dplyr::select("product_id", content_guid = "guid", "app_mode")
  }

  published |>
    dplyr::left_join(latest, by = c("product_id", "content_guid")) |>
    dplyr::mutate(
      month = usage_month(.data$timestamp),
      app_mode = usage_label_app_mode(.data$app_mode)
    ) |>
    dplyr::group_by(.data$month, .data$product_id, .data$app_mode) |>
    dplyr::summarise(
      deployments = as.numeric(dplyr::n()),
      unique_content = as.numeric(dplyr::n_distinct(.data$content_guid)),
      .groups = "drop"
    ) |>
    dplyr::as_tibble()
}

#' Workbench active users and session starts from curated per-user starts
#' @return list(active_users, sessions)
#' @noRd
usage_read_workbench_sessions <- function(ds, dates) {
  empty <- usage_empty_tables()
  if (is.null(ds)) {
    return(list(active_users = empty$active_users, sessions = empty$sessions))
  }

  ds <- ds |>
    usage_optional_strings("product_id") |>
    dplyr::filter(
      .data$date >= !!dates[1],
      .data$date <= !!dates[2],
      !is.na(.data$user_guid),
      .data$user_guid != ""
    )

  sessions <- ds |>
    dplyr::group_by(.data$date, .data$product_id, .data$session_type) |>
    dplyr::summarise(sessions = sum(.data$sessions_started, na.rm = TRUE)) |>
    dplyr::collect()

  users <- ds |>
    dplyr::distinct(.data$date, .data$product_id, .data$user_guid) |>
    dplyr::collect()

  sessions <- sessions |>
    dplyr::mutate(
      month = usage_month(.data$date),
      product_id = usage_label_product(.data$product_id),
      session_type = usage_label_app_mode(.data$session_type)
    ) |>
    dplyr::group_by(.data$month, .data$product_id, .data$session_type) |>
    dplyr::summarise(
      sessions = as.numeric(sum(.data$sessions)),
      .groups = "drop"
    )

  list(
    active_users = usage_monthly_users(users, "workbench"),
    sessions = dplyr::as_tibble(sessions)
  )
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
#' @param today The date the window ends on. Defaults to the current UTC date.
#' @param require_source If TRUE, stop when none of the input datasets are
#'   available. A readable dataset can still have zero rows in the window.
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
  today = lubridate::today("UTC"),
  require_source = FALSE
) {
  today <- as.Date(today, tz = "UTC")
  window <- usage_window(months, today)
  dates <- c(window[1], today)
  sources <- list(
    hits = usage_open_dataset("connect/content_hits_totals_by_user", base_path),
    sessions = usage_open_dataset(
      "workbench/session_start_totals_by_user",
      base_path
    ),
    published = usage_open_dataset(
      "connect_content_published",
      base_path,
      raw = TRUE
    ),
    connect_beats = usage_open_dataset("connect/heartbeats", base_path),
    workbench_beats = usage_open_dataset("workbench/heartbeats", base_path)
  )
  if (require_source && all(vapply(sources, is.null, logical(1)))) {
    stop(
      "No Chronicle usage datasets were found at ",
      base_path,
      ". Check CHRONICLE_BASE_PATH and the report's read permissions.",
      call. = FALSE
    )
  }
  connect <- usage_read_connect_hits(sources$hits, dates)
  workbench <- usage_read_workbench_sessions(sources$sessions, dates)

  tables <- list(
    active_users = dplyr::bind_rows(
      connect$active_users,
      workbench$active_users
    ),
    content_hits = connect$content_hits,
    content_deployments = usage_read_connect_deployments(
      sources$published,
      base_path,
      dates
    ),
    sessions = workbench$sessions,
    servers = dplyr::bind_rows(
      usage_read_heartbeats(sources$connect_beats, "connect", window, today),
      usage_read_heartbeats(sources$workbench_beats, "workbench", window, today)
    )
  )

  tables <- lapply(tables, function(tbl) {
    keep <- if ("date" %in% names(tbl)) {
      tbl$date >= window[1] & tbl$date <= as.Date(today) - 1
    } else {
      tbl$month >= window[1] & tbl$month <= window[2]
    }
    tbl[keep, ] |>
      dplyr::arrange(dplyr::across(dplyr::everything()))
  })
  attr(tables, "window") <- window
  attr(tables, "as_of") <- as.Date(today)
  tables
}
