test_that("the scheduled report previews and attaches the dashboard export", {
  skip_if_not(
    rmarkdown::pandoc_available(),
    "Pandoc is required to render HTML"
  )
  path <- create_sample_chronicle_data(withr::local_tempdir(), n_days = 7L)
  withr::local_envvar(c(CHRONICLE_BASE_PATH = path))

  source <- system.file(
    "apps/usage-export/usage-export.Rmd",
    package = "chronicle.reports"
  )
  directory <- withr::local_tempdir()
  file.copy(source, directory)
  started <- Sys.Date()
  report <- rmarkdown::render(
    file.path(directory, basename(source)),
    envir = new.env(parent = baseenv()),
    quiet = TRUE
  )
  metadata <- attr(report, "rmd_output_metadata")

  html <- xml2::read_html(report)
  link <- xml2::xml_find_first(html, "//a[@download]")
  filename <- xml2::xml_attr(link, "href")
  expect_identical(metadata$rsc_email_attachments, list(filename))
  expect_true(metadata$rsc_email_suppress_report_attachment)

  attachment <- file.path(directory, filename)
  exported <- chronicle_usage_from_json(attachment)
  as_of <- attr(exported, "as_of")
  expect_true(as_of %in% c(started, Sys.Date()))
  expect_identical(filename, paste0("chronicle-usage-", as_of, ".json"))
  expect_equal(exported, chronicle_usage_data(today = as_of))
  expect_setequal(unique(exported$servers$product), c("connect", "workbench"))

  preview <- xml2::xml_find_first(html, "//details//pre")
  expect_equal(
    xml2::xml_text(preview),
    paste(readLines(attachment), collapse = "\n")
  )
})
