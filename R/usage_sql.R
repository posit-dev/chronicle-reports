# Runs the shared usage SQL in `inst/usage/sql/` with DuckDB.
#
# The same SQL files are run by a separate program with the DuckDB command-line
# tool, so the SQL depends only on the runner contract in
# `inst/usage/README.md`: the session time zone is UTC, every dataset in
# `inst/usage/manifest.json` is a view with exactly the listed columns, and the
# reporting window and as-of date are the one-row table `usage_window`.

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

#' The arrow type a manifest column type is read as
#'
#' Arrow casts each file's column to this type, so files that store a
#' timestamp in another unit or an integer in fewer bits still read.
#' @noRd
usage_arrow_type <- function(type) {
  switch(
    type,
    DATE = arrow::date32(),
    VARCHAR = arrow::utf8(),
    BIGINT = arrow::int64(),
    TIMESTAMPTZ = arrow::timestamp("ns", "UTC"),
    stop("Unsupported usage manifest column type: ", type, call. = FALSE)
  )
}

#' The arrow schema a manifest dataset is opened with
#'
#' Arrow otherwise takes the schema of one file for the whole dataset, so a
#' column that older files lack would be dropped from the newer files too.
#' With this schema, every file's rows get each manifest column, NULL when the
#' file lacks it. It holds only the manifest columns and the partition
#' columns, so other columns are never read.
#' @noRd
usage_dataset_schema <- function(dataset) {
  partitions <- if (dataset$kind == "curated") {
    list(date = arrow::date32())
  } else {
    list(Year = arrow::int32(), Month = arrow::int32(), Day = arrow::int32())
  }
  columns <- lapply(dataset$columns, function(col) usage_arrow_type(col$type))
  names(columns) <- vapply(dataset$columns, `[[`, character(1), "name")
  fields <- c(columns, partitions[setdiff(names(partitions), names(columns))])
  do.call(arrow::schema, fields)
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

  schema <- usage_dataset_schema(dataset)
  if (kind == "curated") {
    # As chronicle_data() opens it, with the schema of every file's columns
    arrow::open_dataset(
      chronicle_fs(path),
      hive_style = TRUE,
      partitioning = arrow::schema(date = arrow::date32()),
      schema = schema,
      format = "parquet"
    )
  } else {
    chronicle_raw_data(dataset$path, base_path, schema = schema)
  }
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
#' types. A column that is NULL, including in the rows of files that lack it,
#' gets its manifest default when it has one. A missing dataset gives an empty
#' view with the same columns.
#' @return `invisible(NULL)`
#' @noRd
usage_register_dataset <- function(con, dataset, base_path, window) {
  ds <- usage_open_dataset(dataset, base_path)

  columns <- vapply(
    dataset$columns,
    function(col) {
      value <- if (is.null(ds)) "NULL" else usage_sql_ident(col$name)
      if (!is.null(col$default)) {
        value <- paste0(
          "COALESCE(", value, ", ", usage_sql_string(col$default), ")"
        )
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
    # Skip the partitions before the window without opening their files.
    # Curated data keeps the day before the window, so the first heartbeat
    # window of the report has its predecessor.
    filter <- if (dataset$kind == "daily") {
      paste0('"Year" >= ', as.integer(format(window[1], "%Y")))
    } else {
      paste0('"date" >= DATE ', usage_sql_string(format(window[1] - 1)))
    }
    paste(select, "FROM", usage_sql_ident(raw), "WHERE", filter)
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

#' Compute the usage tables that have shared SQL with DuckDB
#'
#' @param window Length-2 Date vector from `usage_window()`
#' @param as_of The date the data is taken as of. `servers` runs through the
#'   day before it, and heartbeats after it are ignored.
#' @return Named list of tibbles, one per table in the manifest, with the
#'   columns of `usage_empty_tables()`
#' @noRd
usage_query_tables <- function(base_path, window, as_of) {
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  DBI::dbExecute(con, "SET TimeZone = 'UTC'")
  manifest <- usage_manifest()
  for (dataset in manifest$datasets) {
    usage_register_dataset(con, dataset, base_path, window)
  }
  DBI::dbExecute(
    con,
    "CREATE TABLE usage_window (first_month DATE, last_month DATE, as_of DATE)"
  )
  DBI::dbExecute(
    con,
    paste0(
      "INSERT INTO usage_window VALUES (DATE '",
      format(window[1]),
      "', DATE '",
      format(window[2]),
      "', DATE '",
      format(as.Date(as_of)),
      "')"
    )
  )

  empty <- usage_empty_tables()
  table_names <- unlist(manifest$tables)
  tables <- lapply(stats::setNames(nm = table_names), function(table) {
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
