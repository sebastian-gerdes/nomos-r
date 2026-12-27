# SPDX-License-Identifier: MPL-2.0

instant <- function(ms, tz) {
  as.POSIXct(as.numeric(ms) / 1000, origin = "1970-01-01", tz = tz)
}

flag <- function(x) {
  if (any(!x %in% c(0, 1))) {
    cli::cli_abort("Expected a Nomos flag to be 0 or 1.")
  }
  as.logical(x)
}

task_state <- function(x, tz) {
  day <- as.Date(as.character(x$date), format = "%Y-%m-%d")
  if (any(is.na(day) & (!is.na(x$date) | !is.na(x$time)))) {
    cli::cli_abort("Invalid or missing start date.")
  }
  tibble::tibble(
    task_id = as.character(x$id),
    title = as.character(x$title),
    revision = as.integer(x$revision),
    created_at = instant(x$created, tz),
    completed_at = instant(x$completed, tz),
    start_date = day,
    start_time = as.character(x$time),
    deleted = flag(x$deleted),
    observed = flag(x$observed),
    notify_on_start = flag(x$notifyOnStart)
  )
}

decode_payloads <- function(events) {
  rows <- lapply(seq_len(nrow(events)), function(i) {
    row <- tryCatch(
      jsonlite::parse_json(events$payload[[i]]),
      error = function(e) NULL
    )
    if (!all(state_fields %in% names(row)) ||
        !identical(row$id, events$taskId[[i]])) {
      seq_id <- events$sequence[[i]]
      cli::cli_abort("Invalid or mismatched payload at sequence {seq_id}.")
    }
    row
  })

  # Explicit types also handle empty histories and entirely null columns.
  column <- function(name, type, optional = FALSE) {
    vapply(rows, function(row) {
      value <- row[[name]]
      if (optional && is.null(value)) type else value
    }, type, USE.NAMES = FALSE)
  }
  list(
    id = column("id", character(1)),
    title = column("title", character(1)),
    revision = column("revision", numeric(1)),
    created = column("created", numeric(1)),
    completed = column("completed", NA_real_, TRUE),
    date = column("date", NA_character_, TRUE),
    time = column("time", NA_character_, TRUE),
    deleted = column("deleted", logical(1)),
    observed = column("observed", logical(1)),
    notifyOnStart = column("notifyOnStart", logical(1))
  )
}
