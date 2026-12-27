# SPDX-License-Identifier: MPL-2.0

example_path <- system.file("extdata", "example.sqlite", package = "nomos")

variant <- function(...) {
  path <- tempfile(fileext = ".sqlite")
  file.copy(example_path, path)
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  for (sql in c(...)) DBI::dbExecute(con, sql)
  path
}

test_that("history preserves previous schedules and links to current tasks", {
  before <- tools::md5sum(example_path)
  x <- read_nomos(example_path)
  expect_identical(tools::md5sum(example_path), before)
  expect_true(tibble::is_tibble(x$tasks))
  expect_true(tibble::is_tibble(x$events))
  expect_identical(x$tasks$deleted, c(FALSE, FALSE, TRUE))
  expect_equal(x$events$sequence, 1:7)
  expect_identical(x$events$task_id[2], x$tasks$task_id[1])
  expect_identical(x$events$title[2], "Bücher zurückgeben")
  expect_equal(x$events$start_time[2], "09:30")
  expect_equal(x$tasks$start_date[1], as.Date("2026-01-06"))
  expect_identical(x$tasks$start_time[1], NA_character_)
  expect_equal(x$tasks$completed_at[2], x$events$at[5])
})

test_that("time zones affect display and preserve milliseconds", {
  x <- read_nomos(example_path, "Europe/Berlin")
  expect_equal(round(as.numeric(x$events$at[1]) * 1000) - 1767225600000, 123)
  expect_equal(format(x$tasks$created_at[1], "%H:%M"), "01:00")
  expect_equal(x$events$start_time[2], "09:30")
  expect_error(read_nomos(example_path, "Moon"), "time zone")
})

test_that("empty snapshots retain all column types", {
  full <- read_nomos(example_path)
  empty <- read_nomos(variant("DELETE FROM events", "DELETE FROM tasks"))
  expect_identical(empty, lapply(full, function(x) x[0, ]))
})

test_that("bad snapshots fail explicitly", {
  path <- tempfile()
  expect_error(read_nomos(path), "existing")
  expect_false(file.exists(path))
  expect_error(read_nomos(variant("PRAGMA user_version=2")), "schema")
  expect_error(read_nomos(variant("DROP TABLE tasks")), "Missing Nomos")
  expect_error(read_nomos(variant("UPDATE events SET version=2")), "event version")
  bad <- variant("UPDATE events SET payload='{' WHERE sequence=2")
  expect_error(read_nomos(bad), "sequence 2")
  expect_error(read_nomos(variant("DELETE FROM tasks")), "missing task")
})
