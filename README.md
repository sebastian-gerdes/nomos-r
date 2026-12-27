# nomos

Read a local SQLite snapshot from the Nomos Android prototype (Room schema 1).
In the app, choose **Settings → Export snapshot**. Copy the completed file
to your computer. The export contains unencrypted titles, including deleted
tasks and earlier edits. Keep personal snapshots out of source control.

## Install

Use R 4.1 or later. From the directory containing the source archive, run

```r
install.packages(c("cli", "DBI", "jsonlite", "RSQLite", "tibble"))
install.packages("nomos_0.1.0.tar.gz", repos = NULL, type = "source")
```

## Explore

```r
library(nomos)
library(dplyr)  # optional, used in the analysis below

path <- system.file("extdata", "example.sqlite", package = "nomos")
# Replace path with the location of your export.
x <- read_nomos(path, tz = "Europe/Berlin")

# Keep open tasks, including snoozed tasks.
x$tasks |>
  filter(!deleted, is.na(completed_at)) |>
  select(task_id, title, start_date, start_time)

# Count snoozes for every task, including those never snoozed.
x$tasks |>
  select(task_id, title) |>
  left_join(
    x$events |> filter(action == "Snoozed") |> count(task_id, name = "snoozes"),
    by = "task_id"
  ) |>
  mutate(snoozes = coalesce(snoozes, 0L))

# Follow one task through all recorded changes.
id <- x$tasks$task_id[[1]]
x$events |>
  filter(task_id == id) |>
  select(sequence, at, source, action, title, start_date, start_time)
```

Each event contains the task state **after** the action. Use sequence for
ordering. Revisions can repeat, and device clocks can change. Joining the
current title onto every historical event can hide past edits.

Created, completed and event instants use POSIXct with millisecond precision.
The display zone defaults to UTC. The schedule uses a local Date and optional
ISO time string. A missing time with a date means midnight. The device may
move between time zones before activation. A recorded activation can also occur
later than the scheduled time. See `?read_nomos` for the column definitions.

The reader loads the entire export in memory. It checks schema and event
versions, required fields and task references. It does not replay the history
or infer which tasks are currently active.

## Development

The package includes a fictional example with three tasks and seven events.
From the unpacked source directory, run `roxygen2::roxygenise()` to regenerate
the help page and namespace, then `testthat::test_local()` to run tests.
Replace the placeholder maintainer details in DESCRIPTION before publishing.

## License

Nomos is licensed under the [Mozilla Public License 2.0](inst/LICENSE.md).
To read the full text after installation, run
`file.show(system.file("LICENSE.md", package = "nomos"))`.
