local_fixed_today <- function(env = parent.frame()) {
  read <- chronicle_usage_data
  local_mocked_bindings(
    chronicle_usage_data = function(base_path) {
      read(base_path, today = USAGE_TEST_TODAY)
    },
    .env = env
  )
}

local_usage_fixture <- function(env = parent.frame()) {
  path <- create_usage_fixture()
  withr::defer(unlink(path, recursive = TRUE), envir = env)
  path
}

test_that("export writes the same tables as the two-step export", {
  local_fixed_today()
  base <- local_usage_fixture()
  file <- withr::local_tempfile(fileext = ".json")

  expect_message(
    result <- chronicle_usage_export(file, base),
    file,
    fixed = TRUE
  )

  expect_equal(result, file)
  expect_equal(chronicle_usage_from_json(file), chronicle_usage_data(base))
})

test_that("export reads CHRONICLE_BASE_PATH by default", {
  local_fixed_today()
  withr::local_envvar(CHRONICLE_BASE_PATH = local_usage_fixture())
  file <- withr::local_tempfile(fileext = ".json")

  suppressMessages(chronicle_usage_export(file))
  expect_true(file.exists(file))
})

test_that("export writes a file when only one product has data", {
  local_fixed_today()
  base <- local_usage_fixture()
  unlink(file.path(base, "curated", "v2", "workbench"), recursive = TRUE)
  file <- withr::local_tempfile(fileext = ".json")

  suppressMessages(chronicle_usage_export(file, base))
  tables <- chronicle_usage_from_json(file)
  expect_equal(nrow(tables$sessions), 0)
  expect_gt(nrow(tables$content_hits), 0)
})

test_that("export with no data fails and keeps an existing file", {
  base <- withr::local_tempdir()
  file <- withr::local_tempfile(fileext = ".json", lines = "last month")

  error <- expect_error(suppressMessages(chronicle_usage_export(file, base)))
  text <- conditionMessage(error)
  expect_match(text, base, fixed = TRUE)
  expect_match(text, "permission")
  expect_match(text, "30 hours")
  expect_match(text, "2026.06.0", fixed = TRUE)
  expect_equal(readLines(file), "last month")
})

test_that("a read error gives the base path and keeps an existing file", {
  local_mocked_bindings(
    chronicle_usage_data = function(base_path) stop("AWS Error ACCESS_DENIED")
  )
  file <- withr::local_tempfile(fileext = ".json", lines = "last month")

  error <- expect_error(chronicle_usage_export(file, "s3://bucket/prefix"))
  expect_match(conditionMessage(error), "s3://bucket/prefix", fixed = TRUE)
  expect_match(conditionMessage(error), "AWS Error ACCESS_DENIED", fixed = TRUE)
  expect_equal(readLines(file), "last month")
})

test_that("export fails when the output folder does not exist", {
  local_fixed_today()
  base <- local_usage_fixture()
  file <- file.path(withr::local_tempdir(), "missing", "usage.json")

  messages <- character()
  error <- expect_error(suppressWarnings(withCallingHandlers(
    chronicle_usage_export(file, base),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )))

  # The write itself failed, and success was not reported
  expect_no_match(
    conditionMessage(error),
    "No usage data found|Could not read Chronicle data|could not find function"
  )
  expect_false(any(startsWith(messages, "Wrote")))
})

test_that("an interrupted write keeps an existing file and leaves nothing else", {
  local_fixed_today()
  base <- local_usage_fixture()
  local_mocked_bindings(
    chronicle_usage_to_json = function(tables, path) {
      writeLines("{ \"schema_ver", path)
      stop("No space left on device")
    }
  )
  folder <- withr::local_tempdir()
  file <- file.path(folder, "usage.json")
  writeLines("last month", file)

  expect_error(
    suppressMessages(chronicle_usage_export(file, base)),
    "No space left on device"
  )
  expect_equal(readLines(file), "last month")
  expect_equal(list.files(folder, all.files = TRUE, no.. = TRUE), "usage.json")
})

test_that("a successful export replaces an existing file", {
  local_fixed_today()
  base <- local_usage_fixture()
  folder <- withr::local_tempdir()
  file <- file.path(folder, "usage.json")
  writeLines("last month", file)

  suppressMessages(chronicle_usage_export(file, base))
  expect_equal(chronicle_usage_from_json(file), chronicle_usage_data(base))
  expect_equal(list.files(folder, all.files = TRUE, no.. = TRUE), "usage.json")
})

test_that("export fails when the finished file cannot be moved into place", {
  local_fixed_today()
  base <- local_usage_fixture()
  folder <- withr::local_tempdir()
  target <- file.path(folder, "usage.json")
  dir.create(target)

  expect_error(
    suppressWarnings(suppressMessages(chronicle_usage_export(target, base))),
    "Could not write"
  )
})
