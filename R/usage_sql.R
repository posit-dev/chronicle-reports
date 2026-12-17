# Runs the shared usage SQL in `inst/usage/sql/` with DuckDB.
#
# The same SQL files are run by a separate program with the DuckDB command-line
# tool, so the SQL depends only on the runner contract in
# `inst/usage/README.md`: the session time zone is UTC, every dataset in
# `inst/usage/manifest.json` is a view with exactly the listed columns, and the
# reporting window is the one-row table `usage_window`.

#' Directory holding the shared usage SQL, manifest and golden cases
#' @noRd
usage_sql_dir <- function() {
  dir <- system.file("usage", package = "chronicle.reports")
  if (!nzchar(dir)) {
    stop("The usage SQL directory is missing from chronicle.reports", call. = FALSE)
  }
  dir
}

#' The parsed usage manifest
#' @noRd
usage_manifest <- function() {
  jsonlite::fromJSON(
    file.path(usage_sql_dir(), "manifest.json"),
    simplifyVector = FALSE
  )
}

#' Whether a dataset directory holds at least one Parquet file
#'
#' On S3, a failed listing returns TRUE so that opening the dataset surfaces
#' the real error, as [chronicle_dataset_exists()] does.
#' @noRd
usage_has_parquet <- function(path) {
  if (!startsWith(path, "s3://")) {
    files <- list.files(path, pattern = "\\.parquet$", recursive = TRUE)
    return(length(files) > 0)
  }
  tryCatch(
    {
      fs <- chronicle_fs(path)
      selector <- arrow::FileSelector$create("", recursive = TRUE)
      info <- fs$GetFileInfo(selector)
      any(vapply(
        info,
        function(fi) {
          fi$type == arrow::FileType$File && endsWith(fi$path, ".parquet")
        },
        logical(1)
      ))
    },
    error = function(e) TRUE
  )
}

#' Open a manifest dataset with arrow, or NULL (with a message) when it is
#' missing or holds no data
#' @noRd
usage_open_dataset <- function(dataset, base_path) {
  kind <- dataset$kind
  path <- chronicle_path(base_path, dataset$path, kind)
  if (!chronicle_dataset_exists(path)) {
    if (kind == "curated") {
      # chronicle_data() explains why a curated dataset may not exist yet
      return(chronicle_data(dataset$path, base_path))
    }
    message("Chronicle dataset '", dataset$path, "' not found at ", path)
    return(NULL)
  }
  if (!usage_has_parquet(path)) {
    message("Chronicle dataset '", dataset$path, "' has no data at ", path)
    return(NULL)
  }

  ds <- if (kind == "curated") {
    chronicle_data(dataset$path, base_path)
  } else {
    chronicle_raw_data(dataset$path, base_path)
  }
  partitions <- if (kind == "curated") "date" else c("Year", "Month", "Day")
  if (length(setdiff(names(ds$schema), partitions)) == 0) {
    message("Chronicle dataset '", dataset$path, "' has no columns at ", path)
    return(NULL)
  }
  ds
}

#' Quote a SQL identifier
#' @noRd
usage_sql_ident <- function(x) {
  paste0('"', gsub('"', '""', x, fixed = TRUE), '"')
}

#' Quote a SQL string literal
#' @noRd
usage_sql_string <- function(x) {
  paste0("'", gsub("'", "''", x, fixed = TRUE), "'")
}

#' Create the view a manifest dataset describes
#'
#' The view selects exactly the manifest's columns, cast to the manifest's
#' types. A column the data lacks is filled with its manifest default, or NULL.
#' A missing dataset gives an empty view with the same columns.
#' @return `invisible(NULL)`
#' @noRd
usage_register_dataset <- function(con, dataset, base_path, window) {
  ds <- usage_open_dataset(dataset, base_path)
  present <- if (is.null(ds)) character() else names(ds$schema)

  columns <- vapply(
    dataset$columns,
    function(col) {
      value <- if (col$name %in% present) {
        usage_sql_ident(col$name)
      } else if (!is.null(col$default)) {
        usage_sql_string(col$default)
      } else {
        "NULL"
      }
      paste0(
        "CAST(", value, " AS ", col$type, ") AS ", usage_sql_ident(col$name)
      )
    },
    character(1)
  )
  select <- paste0("SELECT ", paste(columns, collapse = ", "))

  sql <- if (is.null(ds)) {
    paste(select, "WHERE FALSE")
  } else {
    raw <- paste0(dataset$view, "__raw")
    duckdb::duckdb_register_arrow(con, raw, ds)
    sql <- paste(select, "FROM", usage_sql_ident(raw))
    if (dataset$kind == "daily") {
      # Skip the YYYY/ directories before the window without opening them
      year <- as.integer(format(window[1], "%Y"))
      sql <- paste0(sql, ' WHERE "Year" >= ', year)
    }
    sql
  }

  DBI::dbExecute(
    con,
    paste("CREATE VIEW", usage_sql_ident(dataset$view), "AS", sql)
  )
  invisible(NULL)
}

#' Run the shared SQL for one usage table
#' @noRd
usage_run_sql <- function(con, table) {
  path <- file.path(usage_sql_dir(), "sql", paste0(table, ".sql"))
  sql <- paste(readLines(path, warn = FALSE), collapse = "\n")
  DBI::dbGetQuery(con, sql)
}

#' Compute the four usage tables with DuckDB
#'
#' @param window Length-2 Date vector from `usage_window()`
#' @return Named list of tibbles with the columns of `usage_empty_tables()`
#' @noRd
usage_query_tables <- function(base_path, window) {
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  DBI::dbExecute(con, "SET TimeZone = 'UTC'")
  manifest <- usage_manifest()
  for (dataset in manifest$datasets) {
    usage_register_dataset(con, dataset, base_path, window)
  }
  DBI::dbExecute(
    con,
    "CREATE TABLE usage_window (first_month DATE, last_month DATE)"
  )
  DBI::dbExecute(
    con,
    paste0(
      "INSERT INTO usage_window VALUES (DATE '",
      format(window[1]),
      "', DATE '",
      format(window[2]),
      "')"
    )
  )

  empty <- usage_empty_tables()
  tables <- lapply(stats::setNames(nm = names(empty)), function(table) {
    result <- usage_run_sql(con, table)
    template <- empty[[table]]
    for (col in names(template)) {
      result[[col]] <- usage_as_type(result[[col]], template[[col]])
    }
    dplyr::as_tibble(result[names(template)])
  })
  tables
}

#' Convert a query result column to the type of the template column
#' @noRd
usage_as_type <- function(x, template) {
  if (inherits(template, "Date")) {
    as.Date(x)
  } else if (is.logical(template)) {
    as.logical(x)
  } else if (is.numeric(template)) {
    as.numeric(x)
  } else {
    as.character(x)
  }
}
