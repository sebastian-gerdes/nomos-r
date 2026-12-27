# SPDX-License-Identifier: MPL-2.0

#' Read a Nomos SQLite snapshot
#'
#' Import the file produced by Settings > Export snapshot in Nomos for
#' Android (schema version 1). The file is opened read-only. Deleted rows
#' and their history are included.
#'
#' @param path Path to a local SQLite snapshot.
#' @param tz Time zone for displaying instants, such as `"Europe/Berlin"`.
#'   Defaults to `"UTC"`. Scheduled dates and times stay local.
#' @return A named list of two tibbles linked by `task_id`.
#'   * `tasks` contains one current row per task, ordered by creation
#'     time and ID. `notified` records whether notification handling is done.
#'   * `events` contains one row per recorded action, ordered by `sequence`.
#'     `event_id`, `source`, `action`, `at`, `zone`, `version` and the original
#'     JSON `payload` accompany the task state just after the action.
#'     Nomos does not record `notified` in the payload.
#'
#'   Both tables contain `task_id`, `title`, `revision`, `created_at`,
#'   `completed_at`, `start_date`, `start_time`, `deleted`, `observed` and
#'   `notify_on_start`. Instants are POSIXct, flags are logical and IDs
#'   are character. `start_date` is a Date and `start_time` is local ISO
#'   text. A date without a time means local midnight. Missing values
#'   are typed NAs. The event zone describes where the action occurred.
#' @examples
#' path <- system.file("extdata", "example.sqlite", package = "nomos")
#' snapshot <- read_nomos(path)
#' snapshot$tasks
#' subset(snapshot$events, action == "Snoozed")
#' @export
read_nomos <- function(path, tz = "UTC") {
  if (!is.character(path) || length(path) != 1L || !file.exists(path) ||
      dir.exists(path)) {
    cli::cli_abort("Supply an existing local snapshot file as {.arg path}.")
  }
  if (!is.character(tz) || length(tz) != 1L || !tz %in% c("UTC", OlsonNames())) {
    cli::cli_abort("Supply a valid time zone as {.arg tz}.")
  }

  con <- DBI::dbConnect(
    RSQLite::SQLite(), normalizePath(path), flags = RSQLite::SQLITE_RO,
    bigint = "numeric"
  )
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  version <- DBI::dbGetQuery(con, "PRAGMA user_version")[[1]]
  if (version != 1L) {
    cli::cli_abort("Expected Nomos schema version 1, found {version}.")
  }

  tasks <- read_table(con, "tasks", c(state_fields, "notified"), "created, id")
  events <- read_table(con, "events", event_fields, "sequence")
  if (anyNA(events$version) || any(events$version != 1L)) {
    cli::cli_abort("Only Nomos event version 1 is supported.")
  }
  if (any(!events$taskId %in% tasks$id)) {
    cli::cli_abort("An event refers to a missing task.")
  }

  current <- task_state(tasks, tz)
  current$notified <- flag(tasks$notified)
  history <- tibble::tibble(
    sequence = as.numeric(events$sequence),
    event_id = as.character(events$eventId),
    source = as.character(events$source),
    action = as.character(events$action),
    at = instant(events$at, tz),
    zone = as.character(events$zone),
    version = as.integer(events$version),
    payload = as.character(events$payload),
    task_state(decode_payloads(events), tz)
  )
  list(tasks = current, events = history)
}

state_fields <- c(
  "id", "title", "created", "revision", "date", "time", "completed",
  "deleted", "observed", "notifyOnStart"
)

event_fields <- c(
  "sequence", "eventId", "taskId", "source", "action", "at", "zone",
  "version", "payload"
)

read_table <- function(con, table, fields, order_by) {
  if (!DBI::dbExistsTable(con, table)) {
    cli::cli_abort("Missing Nomos table {.val {table}}.")
  }
  missing <- setdiff(fields, DBI::dbListFields(con, table))
  if (length(missing)) {
    cli::cli_abort("Missing columns in {table}: {.val {missing}}.")
  }
  # Only internal constants enter the query.
  sql <- sprintf("SELECT %s FROM %s ORDER BY %s", paste(fields, collapse = ", "),
                 table, order_by)
  DBI::dbGetQuery(con, sql)
}
