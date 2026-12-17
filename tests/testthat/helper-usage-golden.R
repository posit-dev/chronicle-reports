#' Directories of the golden usage cases shipped with the package
#' @noRd
usage_golden_cases <- function() {
  root <- system.file("usage", "testdata", package = "chronicle.reports")
  if (!nzchar(root) || !dir.exists(root)) {
    stop("Golden case directory inst/usage/testdata is missing", call. = FALSE)
  }
  list.dirs(root, recursive = FALSE)
}

#' Whether two usage JSON files hold the same report, ignoring when and by what
#' they were generated and the difference between `5` and `5.0`
#'
#' @return TRUE or FALSE. When FALSE, the `diff` attribute holds the
#'   differences that [all.equal()] found.
#' @noRd
usage_json_equal <- function(actual_path, expected_path) {
  read <- function(path) {
    parsed <- jsonlite::fromJSON(path, simplifyVector = FALSE)
    parsed[setdiff(names(parsed), c("generated_at", "generator"))]
  }
  result <- all.equal(read(actual_path), read(expected_path))
  if (isTRUE(result)) {
    return(TRUE)
  }
  structure(FALSE, diff = result)
}
