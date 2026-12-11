render_usage_report <- function(directory) {
  skip_if_not_installed("rmarkdown")
  skip_if_not(
    rmarkdown::pandoc_available(),
    "Pandoc is required to render HTML"
  )
  source <- system.file(
    "apps/usage-export/usage-export.Rmd",
    package = "chronicle.reports"
  )
  file.copy(source, directory)
  rmarkdown::render(
    file.path(directory, basename(source)),
    envir = new.env(parent = baseenv()),
    quiet = TRUE
  )
}

test_that("the scheduled report previews and attaches the dashboard export", {
  skip_if_not_installed("xml2")
  path <- create_sample_chronicle_data(withr::local_tempdir(), n_days = 7L)
  withr::local_envvar(c(CHRONICLE_BASE_PATH = path))
  directory <- withr::local_tempdir()
  started <- lubridate::today("UTC")
  report <- render_usage_report(directory)
  metadata <- attr(report, "rmd_output_metadata")

  html <- xml2::read_html(report)
  link <- xml2::xml_find_first(html, "//a[@download]")
  filename <- xml2::xml_attr(link, "href")
  expect_identical(metadata$rsc_email_attachments, list(filename))
  expect_true(metadata$rsc_email_suppress_report_attachment)

  attachment <- file.path(directory, filename)
  exported <- chronicle_usage_from_json(attachment)
  as_of <- attr(exported, "as_of")
  expect_true(as_of %in% c(started, lubridate::today("UTC")))
  expect_identical(filename, paste0("chronicle-usage-", as_of, ".json"))
  expect_equal(exported, chronicle_usage_data(today = as_of))
  expect_setequal(unique(exported$servers$product), c("connect", "workbench"))

  preview <- xml2::xml_find_first(html, "//details//pre")
  expect_equal(
    xml2::xml_text(preview),
    paste(readLines(attachment), collapse = "\n")
  )
})

test_that("a scheduled render fails before writing JSON for a missing source", {
  directory <- withr::local_tempdir()
  withr::local_envvar(c(CHRONICLE_BASE_PATH = file.path(directory, "missing")))
  expect_error(render_usage_report(directory), "Check CHRONICLE_BASE_PATH")
  expect_length(list.files(directory, pattern = "\\.json$"), 0)
})

test_that("a scheduled render fails if one product directory is inaccessible", {
  skip_on_os("windows")
  path <- create_usage_fixture(withr::local_tempdir())
  withr::local_envvar(c(CHRONICLE_BASE_PATH = path))
  workbench <- file.path(path, "curated/v2/workbench")
  withr::defer(Sys.chmod(workbench, "0700"))
  Sys.chmod(workbench, "0000")
  skip_if(
    file.access(workbench, 1L) == 0L,
    "User can traverse restricted directories"
  )

  directory <- withr::local_tempdir()
  expect_error(render_usage_report(directory), "workbench")
  expect_length(list.files(directory, pattern = "\\.json$"), 0)
})

test_that("a readable source with no recent activity can export empty tables", {
  directory <- withr::local_tempdir()
  path <- withr::local_tempdir()
  withr::local_envvar(c(CHRONICLE_BASE_PATH = path))
  write_usage_heartbeats(
    data.frame(
      timestamp = as.POSIXct("2000-01-01", tz = "UTC"),
      host_name = "a"
    ),
    path,
    "workbench/heartbeats"
  )
  report <- render_usage_report(directory)
  attachment <- attr(report, "rmd_output_metadata")$rsc_email_attachments[[1]]
  tables <- chronicle_usage_from_json(file.path(directory, attachment))
  expect_true(all(vapply(tables, nrow, integer(1)) == 0))
})
