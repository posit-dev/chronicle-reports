test_that("golden cases exist", {
  expect_gte(length(usage_golden_cases()), 19)
})

for (tz in c("UTC", "America/New_York")) {
  test_that(paste("every golden case matches its expected JSON in", tz), {
    withr::local_timezone(tz)
    for (case in usage_golden_cases()) {
      spec <- jsonlite::fromJSON(file.path(case, "case.json"))
      tables <- suppressMessages(chronicle_usage_data(
        file.path(case, "data"),
        months = spec$months,
        today = as.Date(spec$today)
      ))
      out <- withr::local_tempfile(fileext = ".json")
      chronicle_usage_to_json(tables, out)
      equal <- usage_json_equal(out, file.path(case, "expected.json"))
      expect_true(
        isTRUE(equal),
        label = basename(case),
        info = paste(attr(equal, "diff"), collapse = "\n")
      )
    }
  })
}
