#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(DBI)
  library(RSQLite)
})

args <- commandArgs(trailingOnly = TRUE)
confirmed <- "--confirm" %in% args
positional_args <- args[!startsWith(args, "--")]

db_file <- if (length(positional_args) >= 1) {
  positional_args[[1]]
} else {
  Sys.getenv("MS_DB_FILE", "ms-app/ms_projects.db")
}

timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
backup_file <- if (length(positional_args) >= 2) {
  positional_args[[2]]
} else {
  file.path(
    dirname(db_file),
    paste0(tools::file_path_sans_ext(basename(db_file)), "_before_project_cleanup_", timestamp, ".sqlite")
  )
}

if (!file.exists(db_file)) {
  stop("Database does not exist: ", db_file)
}
if (file.exists(backup_file)) {
  stop("Backup destination already exists: ", backup_file)
}

con <- dbConnect(SQLite(), db_file)
on.exit(dbDisconnect(con), add = TRUE)
invisible(dbExecute(con, "PRAGMA foreign_keys = ON"))
invisible(dbExecute(con, "PRAGMA busy_timeout = 10000"))

integrity <- dbGetQuery(con, "PRAGMA integrity_check")[[1]][[1]]
if (!identical(integrity, "ok")) {
  stop("Source database integrity check failed: ", integrity)
}

if (!"projects" %in% dbListTables(con)) {
  stop("Required table is missing: projects")
}

project_foreign_keys <- lapply(dbListTables(con), function(table_name) {
  foreign_keys <- dbGetQuery(
    con,
    paste0("PRAGMA foreign_key_list(", dbQuoteIdentifier(con, table_name), ")")
  )
  foreign_keys <- foreign_keys[foreign_keys$table == "projects", , drop = FALSE]
  if (nrow(foreign_keys) == 0) return(NULL)
  list(table = table_name, columns = unique(foreign_keys$from))
})
project_foreign_keys <- Filter(Negate(is.null), project_foreign_keys)
project_foreign_keys <- project_foreign_keys[
  order(vapply(project_foreign_keys, `[[`, character(1), "table"))
]

project_row_predicate <- function(link) {
  paste(
    paste0(dbQuoteIdentifier(con, link$columns), " IS NOT NULL"),
    collapse = " OR "
  )
}

count_linked_rows <- function(link) {
  dbGetQuery(
    con,
    paste0(
      "SELECT COUNT(*) AS n FROM ",
      dbQuoteIdentifier(con, link$table),
      " WHERE ",
      project_row_predicate(link)
    )
  )$n[[1]]
}

counts <- c(
  projects = dbGetQuery(con, "SELECT COUNT(*) AS n FROM projects")$n[[1]],
  setNames(
    vapply(project_foreign_keys, count_linked_rows, numeric(1)),
    vapply(project_foreign_keys, `[[`, character(1), "table")
  )
)

message("Project-linked rows that would be removed:")
for (table_name in names(counts)) {
  message("  ", table_name, ": ", counts[[table_name]])
}

if (!confirmed) {
  stop(
    "Dry run only; no rows were changed. Stop the application, verify the counts, ",
    "then run again with --confirm."
  )
}

backup_con <- dbConnect(SQLite(), backup_file)
on.exit(dbDisconnect(backup_con), add = TRUE)
RSQLite::sqliteCopyDatabase(con, backup_con)

backup_integrity <- dbGetQuery(backup_con, "PRAGMA integrity_check")[[1]][[1]]
if (!identical(backup_integrity, "ok")) {
  stop("Backup integrity check failed: ", backup_integrity)
}
dbDisconnect(backup_con)

invisible(dbWithTransaction(con, {
  # Delete every directly linked row explicitly instead of relying only on
  # cascades. This also removes legacy orphans created while foreign-key
  # enforcement was disabled and covers newly added project-linked tables.
  for (link in project_foreign_keys) {
    dbExecute(
      con,
      paste0(
        "DELETE FROM ",
        dbQuoteIdentifier(con, link$table),
        " WHERE ",
        project_row_predicate(link)
      )
    )
  }
  dbExecute(con, "DELETE FROM projects")

  sequence_tables <- c(
    "projects",
    vapply(project_foreign_keys, `[[`, character(1), "table")
  )
  placeholders <- paste(rep("?", length(sequence_tables)), collapse = ", ")
  dbExecute(
    con,
    paste0("DELETE FROM sqlite_sequence WHERE name IN (", placeholders, ")"),
    params = as.list(sequence_tables)
  )
}))

foreign_key_violations <- dbGetQuery(con, "PRAGMA foreign_key_check")
if (nrow(foreign_key_violations) > 0) {
  stop("Cleanup finished with foreign-key violations; restore the verified backup.")
}

remaining_projects <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM projects")$n[[1]]
remaining_child_rows <- sum(vapply(project_foreign_keys, count_linked_rows, numeric(1)))
if (remaining_projects != 0 || remaining_child_rows != 0) {
  stop("Cleanup verification failed; restore the verified backup.")
}

message("Project cleanup completed successfully.")
message("Verified pre-cleanup backup: ", normalizePath(backup_file))
message("Users, budget holders, references, controlled options, costs, landing text, and email templates were preserved.")
