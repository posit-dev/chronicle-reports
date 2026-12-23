#' Export the usage report's data to a JSON file
#'
#' Reads Chronicle data and writes the numbers behind the usage report to a
#' small JSON file, in one step. Use it on a server without a browser, or from a
#' scheduled job. The file is the same as the one from the report's
#' **Download data (JSON)** button. It holds only aggregate counts, with no
#' user, content, host or environment identifiers.
#'
#' To open the report from the file, set the `CHRONICLE_USAGE_FILE` environment
#' variable to its full path and run `chronicle_run_app("usage")`.
#'
#' The function stops with an error when it cannot read the data, finds no usage
#' at all, or cannot finish writing the file. In each case it leaves an existing
#' file unchanged, so a scheduled job fails instead of saving an empty file.
#'
#' @param path File to write. An existing file is replaced.
#' @param base_path Base path to Chronicle data directory
#'
#' @return `path`, invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' # Chronicle data on a Connect server
#' chronicle_usage_export(
#'   "chronicle-usage.json",
#'   base_path = "/var/lib/posit-chronicle/data"
#' )
#'
#' # Chronicle data in S3
#' chronicle_usage_export(
#'   "chronicle-usage.json",
#'   base_path = "s3://chronicle-bucket/optional-prefix"
#' )
#' }
chronicle_usage_export <- function(
  path = "chronicle-usage.json",
  base_path = Sys.getenv("CHRONICLE_BASE_PATH", APP_CONFIG$DEFAULT_BASE_PATH)
) {
  tables <- tryCatch(
    chronicle_usage_data(base_path),
    error = function(e) {
      stop(
        "Could not read Chronicle data at '",
        base_path,
        "': ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )

  if (all(vapply(tables, nrow, integer(1)) == 0)) {
    stop(
      "No usage data found at '",
      base_path,
      "', so no file was written. Check that the path is correct, that your ",
      "account has permission to read the files, that Chronicle has been ",
      "collecting data for at least 30 hours, and that the data comes from ",
      "Connect or Workbench 2026.06.0 or later.",
      call. = FALSE
    )
  }

  # Write beside the target and then rename, so that an interrupted write, such as
  # on a full disk, cannot damage an existing file
  partial <- tempfile("chronicle-usage-", tmpdir = dirname(path))
  on.exit(unlink(partial), add = TRUE)
  chronicle_usage_to_json(tables, partial)
  if (!file.rename(partial, path)) {
    stop("Could not write '", path, "'.", call. = FALSE)
  }
  message("Wrote ", path)
  invisible(path)
}
