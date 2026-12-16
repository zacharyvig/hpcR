#' @title Job tracking functions
#'
#' @description These functions provide a generic interface for tracking job
#' submissions and their dependencies. The tracking system uses a backend
#' implementation to store and query job state (e.g., SQLite). The functions
#' allow for registering jobs, updating their status, resolving scheduler job
#' IDs, querying the tracking database, and cascading updates through dependent
#' jobs. Use \code{\link{track}} to configure tracking for a job or sequence.
#' The backend functions below operate directly on a tracking database.
#'
#' @details Job tracking uses the terminology of "upstream" and "downstream"
#' jobs to describe dependencies. An upstream job must complete before a
#' downstream job can start.  The tracking system supports various signals to
#' define the relationship between upstream and downstream jobs, such as
#' "afterok" (downstream job runs only if upstream job completes successfully)
#' and "afternotok" (downstream job runs only if upstream job fails).
#'
#' The tracking generics use a \code{class_tracking_backend}
#' implementation to store and query job state. SQLite is the only backend that
#' is currently supported. Registration expects \code{jobs} to contain
#' \code{object_id}, \code{scheduler_name}, and \code{scheduler_job_id};
#' optional columns correspond to fields in the tracking schema. \code{edges} is
#' a data frame with \code{upstream_object_id}, \code{downstream_object_id}, and
#' \code{signal}. \code{tags} is either a data frame with \code{object_id},
#' \code{key}, and \code{value} columns or a named list of named tag lists,
#' keyed by object ID.
#'
#' Queries return three tibbles from the same SQLite snapshot, named
#' \code{rows}, \code{edges}, and \code{tags}.
#'
#' SQLite retries busy or locked reads and entire rolled-back transactions
#' on fresh connections. Each native lock wait is capped at 250 ms. Delays
#' between attempts are random, with upper bounds of 0.5, 1, 2 and then
#' 4 seconds. Tracking leaves R's random number stream unchanged.
#'
#' The backend timeout limits elapsed time for starting retries. It defaults
#' to \code{getOption("hpcR.tracking_timeout", 40)} seconds. There are at most
#' 40 attempts, including the initial one. Zero disables waiting and retries.
#' Other errors propagate immediately. A successful query that finds no job
#' in \code{tracking_resolve_id()} uses the separate \code{retries} and
#' \code{wait} arguments, with a fresh contention budget for each lookup.
#'
#' @name tracking_generics
#' @param backend A \code{class_tracking_backend} object.
#' @param jobs Job submission rows to register.
#' @param edges Dependency edges between registered jobs.
#' @param tags Named job tags to register.
#' @param row_id Tracking database row identifier.
#' @param status New job status.
#' @param reported_by Reporter for the new status (\code{JOB},
#'   \code{SCHEDULER}, or \code{INFERRED}).
#' @param expected_status Optional compare-and-set status.
#' @param exit_code Optional process exit code.
#' @param end_time Optional end timestamp.
#' @param note Optional explanatory note.
#' @param cascade Whether to cascade an update to dependent jobs.
#' @param scheduler_job_id Scheduler-assigned job identifier.
#' @param scheduler_name Optional scheduler name used to disambiguate IDs.
#' @param retries Number of extra lookups for a scheduler ID not yet registered.
#' @param wait Delay in seconds between these lookups.
#' @param sequence_id Optional sequence identifier used to select rows.
#' @param object_id Optional hpcR object identifier used to select a row.
#' @param dry_run Whether reconciliation should only report proposed actions.
#' @param ... Additional reconciliation options.
#' @return \code{tracking_register()} returns row IDs named by object ID.
#'   \code{tracking_update()} returns \code{TRUE} if exactly one row was
#'   updated. \code{tracking_resolve_id()} returns a row ID or
#'   \code{NA_integer_}. \code{tracking_query()} returns a list of row, edge,
#'   and tag tibbles. \code{tracking_pending()} returns rows requiring
#'   follow-up. \code{tracking_cascade()} returns the number of downstream rows
#'   marked \code{SKIPPED}.
#' @export
tracking_init <- S7::new_generic("tracking_init", "backend", function(backend) {
  S7::S7_dispatch()
})

#' @rdname tracking_generics
#' @export
tracking_register <- S7::new_generic(
  "tracking_register", "backend",
  function(backend, jobs, edges = NULL, tags = NULL) {
    S7::S7_dispatch()
  }
)

#' @rdname tracking_generics
#' @export
tracking_update <- S7::new_generic(
  "tracking_update", "backend",
  function(
    backend, row_id, status, reported_by, expected_status = NULL,
    exit_code = NULL, end_time = NULL, note = NULL, cascade = FALSE
  ) {
    S7::S7_dispatch()
  }
)

#' @rdname tracking_generics
#' @export
tracking_resolve_id <- S7::new_generic(
  "tracking_resolve_id", "backend",
  function(
    backend, scheduler_job_id, scheduler_name = NULL, retries = 0,
    wait = 0.25
  ) {
    S7::S7_dispatch()
  }
)

#' @rdname tracking_generics
#' @export
tracking_query <- S7::new_generic(
  "tracking_query", "backend",
  function(backend, row_id = NULL, sequence_id = NULL, object_id = NULL) {
    S7::S7_dispatch()
  }
)

#' @rdname tracking_generics
#' @export
tracking_pending <- S7::new_generic(
  "tracking_pending", "backend",
  function(backend) {
    S7::S7_dispatch()
  }
)

#' @rdname tracking_generics
#' @export
tracking_cascade <- S7::new_generic(
  "tracking_cascade", "backend",
  function(backend, row_id) {
    S7::S7_dispatch()
  }
)

#' @rdname tracking_generics
#' @export
tracking_reconcile <- S7::new_generic(
  "tracking_reconcile", "backend",
  function(backend, dry_run = TRUE, ...) {
    S7::S7_dispatch()
  }
)

# current schema version; increment when schema changes
.tracking_schema_version <- 1L

.tracking_connect <- function(backend) {
  DBI::dbConnect(
    RSQLite::SQLite(),
    backend@db,
    synchronous = NULL
  )
}

# Only retry SQLite contention. In particular, schema, constraint and I/O
# errors must reach the caller immediately with the original condition.
.tracking_is_busy <- function(error) {
  grepl(
    paste0(
      "^database (table |schema )?is (locked|busy)(:|$)|",
      "^SQLITE_(BUSY|LOCKED)(_[A-Z0-9]+)*\\b"
    ),
    conditionMessage(error), ignore.case = TRUE, perl = TRUE
  )
}

# Use 28 random bits from a version 4 UUID. Workers can share an R seed,
# and tracking must not advance the user's random stream.
.tracking_jitter <- function(upper) {
  bits <- substr(uuid::UUIDgenerate(use.time = FALSE), 1L, 7L)
  upper * strtoi(bits, base = 16L) / 16^7
}

# Adapted from BrainGnomes retry_sqlite_busy(). Only call with a read or
# a complete transaction that rolls back and disconnects before returning
# an error. The elapsed-time budget limits retries, not successful SQL.
.tracking_retry <- function(timeout, action) {
  checkmate::assert_number(timeout, lower = 0, finite = TRUE)
  deadline <- proc.time()[["elapsed"]] + timeout
  for (attempt in seq_len(40L)) {
    error <- tryCatch(return(action(deadline)), error = identity)
    remaining <- deadline - proc.time()[["elapsed"]]
    if (!.tracking_is_busy(error) || attempt == 40L || remaining <= 0) {
      stop(error)
    }
    upper <- min(0.5 * 2^(attempt - 1L), 4, remaining)
    Sys.sleep(.tracking_jitter(upper))
    if (proc.time()[["elapsed"]] >= deadline) stop(error)
  }
}

.tracking_set_busy_timeout <- function(connection, deadline) {
  remaining <- max(0, deadline - proc.time()[["elapsed"]])
  RSQLite::sqliteSetBusyHandler(connection, as.integer(min(0.25, remaining) * 1000))
}

.tracking_now <- function() {
  format(
    Sys.time(),
    format = "%Y-%m-%dT%H:%M:%OS3Z",
    tz = "UTC"
  )
}

.tracking_db_tables <- function(connection) {
  DBI::dbExecute(connection, "
    CREATE TABLE IF NOT EXISTS job_tracking (
      row_id INTEGER PRIMARY KEY AUTOINCREMENT,
      object_id TEXT NOT NULL,
      sequence_id TEXT,
      job_name TEXT,
      scheduler_name TEXT NOT NULL,
      scheduler_job_id TEXT NOT NULL,
      status TEXT NOT NULL,
      reported_by TEXT NOT NULL,
      parent_row INTEGER,
      submit_time TEXT,
      start_time TEXT,
      end_time TEXT,
      exit_code INTEGER,
      note TEXT,
      job_directory TEXT,
      breadcrumb TEXT,
      created_at TEXT NOT NULL,
      updated_at TEXT NOT NULL,
      UNIQUE (scheduler_name, scheduler_job_id)
    )
  ")
  DBI::dbExecute(connection, "
    CREATE TABLE IF NOT EXISTS job_dependencies (
      upstream_row INTEGER NOT NULL REFERENCES job_tracking(row_id),
      downstream_row INTEGER NOT NULL REFERENCES job_tracking(row_id),
      signal TEXT NOT NULL,
      PRIMARY KEY (upstream_row, downstream_row)
    )
  ")
  DBI::dbExecute(connection, "
    CREATE TABLE IF NOT EXISTS job_tags (
      row_id INTEGER NOT NULL REFERENCES job_tracking(row_id),
      key TEXT NOT NULL,
      value TEXT,
      source TEXT NOT NULL,
      set_at TEXT NOT NULL,
      PRIMARY KEY (row_id, key)
    )
  ")
  DBI::dbExecute(connection, "
    CREATE TABLE IF NOT EXISTS tracking_events (
      event_key TEXT PRIMARY KEY,
      row_id INTEGER,
      applied_at TEXT NOT NULL
    )
  ")
}

# Each attempt gets a fresh connection. A deferred read transaction keeps
# rows, edges and tags in one snapshot without reserving a write lock.
.tracking_with_transaction <- function(backend, code, write = TRUE) {
  timeout <- backend@timeout
  if (!length(timeout)) timeout <- getOption("hpcR.tracking_timeout", 40)
  .tracking_retry(timeout, function(deadline) {
    connection <- .tracking_connect(backend)
    # Cleanup errors must never replay a transaction that already committed.
    on.exit(tryCatch(
      DBI::dbDisconnect(connection),
      error = function(e) cli::cli_abort("Could not close tracking database.", parent = e)
    ))
    .tracking_set_busy_timeout(connection, deadline)
    if (write) DBI::dbExecute(connection, "PRAGMA foreign_keys = ON")
    DBI::dbExecute(connection, if (write) "BEGIN IMMEDIATE" else "BEGIN")
    committed <- FALSE
    on.exit({
      if (!committed) {
        # SQLite can already have rolled back on a statement error.
        try(DBI::dbRollback(connection), silent = TRUE)
      }
    }, add = TRUE, after = FALSE)

    if (write) {
      version <- DBI::dbGetQuery(connection, "PRAGMA user_version")[[1]]
      if (version > .tracking_schema_version) {
        cli::cli_abort(
          paste0(
            "Tracking database schema version ", version,
            " is newer than supported version ", .tracking_schema_version, "."
          ),
          call = NULL
        )
      }
    }
    result <- code(connection)
    # A concurrent reader can still block the upgrade to an exclusive lock.
    if (write) .tracking_set_busy_timeout(connection, deadline)
    DBI::dbCommit(connection)
    committed <- TRUE
    result
  })
}

.tracking_cascade_connection <- function(connection, row_id) {
  root <- DBI::dbGetQuery(
    connection,
    paste(
      "SELECT row_id, status, COALESCE(NULLIF(job_name, ''), object_id)",
      "AS job_label FROM job_tracking WHERE row_id = ?"
    ),
    params = list(row_id)
  )
  if (!nrow(root)) {
    return(0L)
  }

  queue <- data.frame(
    row_id = root$row_id[[1]],
    status = toupper(trimws(root$status[[1]])),
    job_label = root$job_label[[1]],
    stringsAsFactors = FALSE
  )
  visited <- as.character(row_id)
  skipped <- 0L
  now <- .tracking_now()

  while (nrow(queue)) {
    upstream <- queue[1L, , drop = FALSE]
    queue <- queue[-1L, , drop = FALSE]
    upstream_status <- upstream$status[[1]]
    if (
      !upstream_status %in% c("FAILED", "CANCELLED", "COMPLETED", "SKIPPED")
    ) {
      next
    }

    descendants <- DBI::dbGetQuery(
      connection,
      paste(
        "SELECT edge.downstream_row, edge.signal, downstream.status,",
        "COALESCE(NULLIF(upstream.job_name, ''), upstream.object_id)",
        "AS upstream_label",
        "FROM job_dependencies edge",
        "JOIN job_tracking downstream ON downstream.row_id = edge.downstream_row",
        "JOIN job_tracking upstream ON upstream.row_id = edge.upstream_row",
        "WHERE edge.upstream_row = ?"
      ),
      params = list(upstream$row_id[[1]])
    )
    if (!nrow(descendants)) {
      next
    }

    for (i in seq_len(nrow(descendants))) {
      downstream_id <- descendants$downstream_row[[i]]
      downstream_key <- as.character(downstream_id)
      if (downstream_key %in% visited) {
        next
      }
      signal <- tolower(trimws(descendants$signal[[i]]))
      unsatisfied <- if (signal %in% c("afterok", "aftercorr")) {
        upstream_status %in% c("FAILED", "CANCELLED", "SKIPPED")
      } else if (identical(signal, "afternotok")) {
        upstream_status %in% c("COMPLETED", "SKIPPED")
      } else {
        FALSE
      }
      if (!unsatisfied ||
            !identical(toupper(trimws(descendants$status[[i]])), "QUEUED")) {
        next
      }

      note <- sprintf(
        "Skipped because upstream job '%s' did not satisfy %s.",
        descendants$upstream_label[[i]],
        signal
      )
      changed <- DBI::dbExecute(
        connection,
        paste(
          "UPDATE job_tracking SET status = 'SKIPPED',",
          "reported_by = 'INFERRED', end_time = ?, note = ?, updated_at = ?",
          "WHERE row_id = ? AND UPPER(TRIM(status)) = 'QUEUED'"
        ),
        params = list(now, note, now, downstream_id)
      )
      if (changed == 1L) {
        skipped <- skipped + 1L
        visited <- c(visited, downstream_key)
        queue <- rbind(
          queue,
          data.frame(
            row_id = downstream_id,
            status = "SKIPPED",
            job_label = descendants$upstream_label[[i]],
            stringsAsFactors = FALSE
          )
        )
      }
    }
  }
  skipped
}

.tracking_require_columns <- function(data, columns, argument) {
  missing <- setdiff(columns, names(data))
  if (length(missing)) {
    cli::cli_abort(
      sprintf(
        "`%s` is missing required column%s: %s.",
        argument,
        if (length(missing) == 1L) "" else "s",
        paste(missing, collapse = ", ")
      ),
      call = NULL
    )
  }
}

.tracking_normalize_tags <- function(tags) {
  if (is.null(tags) || (is.list(tags) && length(tags) == 0L)) {
    return(data.frame(
      object_id = character(),
      key = character(),
      value = character(),
      stringsAsFactors = FALSE
    ))
  }
  if (is.data.frame(tags)) {
    .tracking_require_columns(tags, c("object_id", "key", "value"), "tags")
    tags <- tags[c("object_id", "key", "value")]
    tags$object_id <- as.character(tags$object_id)
    tags$key <- as.character(tags$key)
    tags$value <- as.character(tags$value)
    return(tags)
  }
  if (!is.list(tags) || is.null(names(tags)) || any(!nzchar(names(tags)))) {
    cli::cli_abort(
      "`tags` must be a data frame or a named list keyed by object ID.",
      call = NULL
    )
  }
  rows <- lapply(names(tags), function(object_id) {
    object_tags <- tags[[object_id]]
    if (is.list(object_tags) && length(object_tags) == 0L) {
      return(data.frame(
        object_id = character(),
        key = character(),
        value = character(),
        stringsAsFactors = FALSE
      ))
    }
    if (!is.list(object_tags) || is.null(names(object_tags))) {
      cli::cli_abort(
        "Each element of `tags` must be a named list.", call = NULL
      )
    }
    data.frame(
      object_id = object_id,
      key = names(object_tags),
      value = vapply(object_tags, as.character, character(1)),
      stringsAsFactors = FALSE
    )
  })
  if (!length(rows)) {
    return(data.frame(
      object_id = character(),
      key = character(),
      value = character(),
      stringsAsFactors = FALSE
    ))
  }
  do.call(rbind, rows)
}

.tracking_db_name <- function(job) {
  job_directory <- job@job_directory@path
  if (!length(job_directory)) {
    job_directory <- getwd()
  }

  job_name <- if (length(job@job_name)) {
    job@job_name
  } else {
    .get_default_job_name()
  }
  file_name <- gsub("[^A-Za-z0-9._-]", "_", job_name)

  file.path(
    path.expand(job_directory),
    ".hpcR",
    paste0("hpcR_", file_name, ".sqlite")
  )
}

.normalize_tracking_db_path <- function(path) {
  normalizePath(path.expand(path), winslash = "/", mustWork = FALSE)
}

.tracking_set_db <- function(job, path) {
  tracking <- job@.tracking
  tracking@db <- path
  .update_job(
    e1 = job,
    e2 = class_job_update(updates = list(.tracking = tracking)),
    warn_overwrite = FALSE,
    use_default_settings = TRUE
  )
}

.resolve_tracking_db <- function(x, .call = rlang::caller_call()) {
  if (is_job(x)) {
    if (!x@.tracking@enabled) {
      return(NULL)
    }

    path <- x@.tracking@db
    if (is.null(path)) {
      path <- .tracking_db_name(x)
    }
    return(.normalize_tracking_db_path(path))
  }

  if (!is_job_sequence(x)) {
    cli::cli_abort(
      "Expected a job or job sequence when resolving a tracking database.",
      call = .call,
      .internal = TRUE
    )
  }

  graph <- x@sequence_graph
  node_ids <- names(graph@node_objects)
  tracked_ids <- node_ids[vapply(
    graph@node_objects,
    function(job) job@.tracking@enabled,
    logical(1)
  )]
  if (!length(tracked_ids)) {
    return(NULL)
  }

  explicit_ids <- tracked_ids[vapply(
    tracked_ids,
    function(node_id) !is.null(graph@node_objects[[node_id]]@.tracking@db),
    logical(1)
  )]
  if (length(explicit_ids)) {
    paths <- vapply(
      explicit_ids,
      function(node_id) {
        .normalize_tracking_db_path(
          graph@node_objects[[node_id]]@.tracking@db
        )
      },
      character(1)
    )
    if (length(unique(paths)) > 1L) {
      labels <- graph@node_labels[explicit_ids]
      labels[is.na(labels) | !nzchar(labels)] <- explicit_ids[
        is.na(labels) | !nzchar(labels)
      ]
      conflicts <- paste0(labels, " -> ", paths)
      cli::cli_abort(
        c(
          "Tracked jobs in this sequence specify different explicit databases.",
          "x" = "A sequence must use one tracking database: {.list {conflicts}}."
        ),
        call = .call
      )
    }
    return(unname(paths[[1]]))
  }

  root_ids <- graph@start_nodes[graph@start_nodes %in% tracked_ids]
  root_id <- if (length(root_ids)) root_ids[[1]] else tracked_ids[[1]]
  path <- .normalize_tracking_db_path(
    .tracking_db_name(graph@node_objects[[root_id]])
  )
  cli::cli_inform(
    "Tracked jobs in this sequence will use {.path {path}}.",
    call = .call
  )
  path
}

.tracking_sequence_edges <- function(sequence) {
  graph <- sequence@sequence_graph
  edges <- graph@edges
  if (!nrow(edges)) {
    return(data.frame(
      upstream_object_id = character(),
      downstream_object_id = character(),
      signal = character(),
      stringsAsFactors = FALSE
    ))
  }

  signals <- vapply(edges$to, function(node_id) {
    signal <- graph@node_objects[[node_id]]@scheduler@sequencing@wait_signal
    if (!length(signal)) {
      return("afterok")
    }
    if (length(signal) != 1L || is.na(signal)) {
      cli::cli_abort(
        "A sequence edge has an invalid {.field wait_signal}.",
        call = NULL,
        .internal = TRUE
      )
    }
    signal
  }, character(1))

  data.frame(
    upstream_object_id = edges$from,
    downstream_object_id = edges$to,
    signal = signals,
    stringsAsFactors = FALSE
  )
}

S7::method(tracking_init, class_tracking_sqlite) <- function(backend) {
  parent <- dirname(backend@db)
  if (!dir.exists(parent)) {
    dir.create(parent, recursive = TRUE, showWarnings = FALSE)
  }
  .tracking_with_transaction(backend, function(connection) {
    .tracking_db_tables(connection)
    required <- c(
      "row_id", "object_id", "sequence_id", "job_name", "scheduler_name",
      "scheduler_job_id", "status", "reported_by", "submit_time",
      "start_time", "end_time", "exit_code", "note", "job_directory",
      "breadcrumb", "created_at", "updated_at"
    )
    missing <- setdiff(required, DBI::dbListFields(connection, "job_tracking"))
    if (length(missing)) {
      cli::cli_abort(
        paste0(
          "Tracking database schema is missing required columns: ",
          paste(missing, collapse = ", "),
          "."
        ),
        call = NULL,
        .internal = TRUE
      )
    }
    DBI::dbExecute(
      connection,
      paste("PRAGMA user_version =", .tracking_schema_version)
    )
  })
  invisible(backend)
}

S7::method(tracking_register, class_tracking_sqlite) <- function(
  backend, jobs, edges = NULL, tags = NULL
) {
  if (!is.data.frame(jobs)) {
    cli::cli_abort("`jobs` must be a data frame.", call = NULL)
  }
  .tracking_require_columns(
    jobs,
    c("object_id", "scheduler_name", "scheduler_job_id"),
    "jobs"
  )
  if (anyDuplicated(jobs$object_id)) {
    cli::cli_abort(
      "`jobs$object_id` values must be unique within a registration.",
      call = NULL
    )
  }
  if (!is.null(edges)) {
    if (!is.data.frame(edges)) {
      cli::cli_abort("`edges` must be a data frame.", call = NULL)
    }
    .tracking_require_columns(
      edges,
      c("upstream_object_id", "downstream_object_id", "signal"),
      "edges"
    )
  } else {
    edges <- data.frame(
      upstream_object_id = character(),
      downstream_object_id = character(),
      signal = character(),
      stringsAsFactors = FALSE
    )
  }
  tags <- .tracking_normalize_tags(tags)
  now <- .tracking_now()
  .tracking_with_transaction(backend, function(connection) {
    # Row IDs from a rolled-back attempt must never escape the transaction.
    row_ids <- stats::setNames(integer(nrow(jobs)), jobs$object_id)
    for (i in seq_len(nrow(jobs))) {
      value <- function(name, default = NA) {
        if (name %in% names(jobs)) jobs[[name]][[i]] else default
      }
      DBI::dbExecute(
        connection,
        paste(
          "INSERT INTO job_tracking",
          "(object_id, sequence_id, job_name, scheduler_name,",
          "scheduler_job_id, status, reported_by, submit_time,",
          "start_time, end_time, exit_code, note, job_directory,",
          "breadcrumb, created_at, updated_at)",
          "VALUES (?, ?, ?, ?, ?, 'QUEUED', 'JOB', ?, ?, ?, ?, ?, ?, ?, ?, ?)"
        ),
        params = list(
          value("object_id"),
          value("sequence_id"),
          value("job_name"),
          value("scheduler_name"),
          value("scheduler_job_id"),
          value("submit_time", now),
          value("start_time"),
          value("end_time"),
          value("exit_code"),
          value("note"),
          value("job_directory"),
          value("breadcrumb"),
          now,
          now
        )
      )
      row_ids[[i]] <- DBI::dbGetQuery(
        connection,
        "SELECT last_insert_rowid() AS row_id"
      )$row_id[[1]]
    }

    lookup_row <- function(object_id) {
      if (object_id %in% names(row_ids)) {
        return(unname(row_ids[[object_id]]))
      }
      found <- DBI::dbGetQuery(
        connection,
        paste(
          "SELECT row_id FROM job_tracking",
          "WHERE object_id = ? ORDER BY row_id DESC LIMIT 1"
        ),
        params = list(object_id)
      )
      if (!nrow(found)) {
        cli::cli_abort(
          "No registered job has object ID {.val {object_id}}.",
          call = NULL
        )
      }
      found$row_id[[1]]
    }

    for (i in seq_len(nrow(edges))) {
      DBI::dbExecute(
        connection,
        paste(
          "INSERT INTO job_dependencies",
          "(upstream_row, downstream_row, signal) VALUES (?, ?, ?)"
        ),
        params = list(
          lookup_row(edges$upstream_object_id[[i]]),
          lookup_row(edges$downstream_object_id[[i]]),
          edges$signal[[i]]
        )
      )
    }

    for (i in seq_len(nrow(tags))) {
      DBI::dbExecute(
        connection,
        paste(
          "INSERT INTO job_tags (row_id, key, value, source, set_at)",
          "VALUES (?, ?, ?, 'SUBMIT', ?)"
        ),
        params = list(
          lookup_row(tags$object_id[[i]]),
          tags$key[[i]],
          as.character(tags$value[[i]]),
          now
        )
      )
    }
    row_ids
  })
}

S7::method(tracking_update, class_tracking_sqlite) <- function(
  backend, row_id, status, reported_by, expected_status = NULL,
  exit_code = NULL, end_time = NULL, note = NULL, cascade = FALSE
) {
  assignments <- c(
    "status = ?",
    "reported_by = ?",
    "exit_code = ?",
    "end_time = ?",
    "note = ?",
    "updated_at = ?"
  )
  where <- "row_id = ?"
  params <- list(
    toupper(status),
    toupper(reported_by),
    if (is.null(exit_code)) NA_integer_ else exit_code,
    if (inherits(end_time, "POSIXt")) {
      format(end_time, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
    } else if (is.null(end_time)) {
      NA_character_
    } else {
      end_time
    },
    if (is.null(note)) NA_character_ else note,
    .tracking_now(),
    row_id
  )
  if (!is.null(expected_status)) {
    where <- paste(where, "AND UPPER(TRIM(status)) = UPPER(TRIM(?))")
    params <- c(params, list(expected_status))
  }
  updated <- .tracking_with_transaction(backend, function(connection) {
    count <- DBI::dbExecute(
      connection,
      paste("UPDATE job_tracking SET", paste(assignments, collapse = ","),
            "WHERE", where),
      params = params
    )
    if (count == 1L && isTRUE(cascade)) {
      .tracking_cascade_connection(connection, row_id)
    }
    count
  })
  updated == 1L
}

S7::method(tracking_resolve_id, class_tracking_sqlite) <- function(
  backend, scheduler_job_id, scheduler_name = NULL, retries = 0, wait = 0.25
) {
  if (!is.numeric(retries) || length(retries) != 1L || is.na(retries) ||
        !is.finite(retries) || retries < 0 ||
    retries >= .Machine$integer.max || retries != as.integer(retries)) {
    cli::cli_abort(
      "`retries` must be a non-negative integer.",
      call = rlang::caller_call()
    )
  }
  if (!is.numeric(wait) || length(wait) != 1L || is.na(wait) ||
        !is.finite(wait) || wait < 0) {
    cli::cli_abort(
      "`wait` must be a finite non-negative number.",
      call = rlang::caller_call()
    )
  }
  query <- "SELECT row_id FROM job_tracking WHERE scheduler_job_id = ?"
  params <- list(scheduler_job_id)
  if (!is.null(scheduler_name)) {
    query <- paste(query, "AND scheduler_name = ?")
    params <- c(params, list(scheduler_name))
  }
  # Polling for a not-yet-registered job is distinct from lock contention.
  # Release the read snapshot before waiting for the submitter.
  for (attempt in seq_len(as.integer(retries) + 1L)) {
    rows <- .tracking_with_transaction(backend, function(connection) {
      DBI::dbGetQuery(connection, paste(query, "LIMIT 2"), params = params)
    }, write = FALSE)
    if (nrow(rows) > 1L) {
      cli::cli_abort(
        "Scheduler job ID is ambiguous; supply {.arg scheduler_name}.",
        call = rlang::caller_call()
      )
    }
    if (nrow(rows) == 1L) {
      return(rows$row_id[[1]])
    }
    if (attempt <= retries) Sys.sleep(wait)
  }
  NA_integer_
}

S7::method(tracking_query, class_tracking_sqlite) <- function(
  backend, row_id = NULL, sequence_id = NULL, object_id = NULL
) {
  selectors <- list(row_id = row_id, sequence_id = sequence_id,
                    object_id = object_id)
  selected <- !vapply(selectors, is.null, logical(1))
  if (sum(selected) > 1L) {
    cli::cli_abort(
      "Supply only one of {.arg row_id}, {.arg sequence_id}, or {.arg object_id}.",
      call = rlang::caller_call()
    )
  }
  .tracking_with_transaction(backend, function(connection) {
    .tracking_query_connection(connection, selectors, selected)
  }, write = FALSE)
}

.tracking_query_connection <- function(connection, selectors, selected) {
  query <- "SELECT * FROM job_tracking"
  params <- list()
  selector <- names(selectors)[selected]
  if (length(selector)) {
    column <- switch(
      selector,
      row_id = "row_id",
      sequence_id = "sequence_id",
      object_id = "object_id"
    )
    query <- paste(query, "WHERE", column, "= ?")
    params <- list(selectors[[selector]])
  }
  rows_query <- if (length(params)) {
    DBI::dbGetQuery(connection, query, params = params)
  } else {
    DBI::dbGetQuery(connection, query)
  }
  rows <- tibble::as_tibble(rows_query)
  row_ids <- rows$row_id
  if (length(row_ids)) {
    placeholders <- paste(rep("?", length(row_ids)), collapse = ", ")
    edges <- DBI::dbGetQuery(
      connection,
      paste(
        "SELECT * FROM job_dependencies WHERE upstream_row IN",
        paste0("(", placeholders, ")"),
        "OR downstream_row IN",
        paste0("(", placeholders, ")")
      ),
      params = c(as.list(row_ids), as.list(row_ids))
    )
    tags <- DBI::dbGetQuery(
      connection,
      paste(
        "SELECT * FROM job_tags WHERE row_id IN",
        paste0("(", placeholders, ")")
      ),
      params = as.list(row_ids)
    )
  } else {
    edges <- DBI::dbGetQuery(
      connection, "SELECT * FROM job_dependencies WHERE 0"
    )
    tags <- DBI::dbGetQuery(connection, "SELECT * FROM job_tags WHERE 0")
  }
  list(
    rows = rows,
    edges = tibble::as_tibble(edges),
    tags = tibble::as_tibble(tags)
  )
}

S7::method(tracking_pending, class_tracking_sqlite) <- function(backend) {
  .tracking_with_transaction(backend, function(connection) {
    tibble::as_tibble(DBI::dbGetQuery(
      connection,
      paste(
        "SELECT * FROM job_tracking",
        "WHERE UPPER(TRIM(status)) NOT IN",
        "('COMPLETED', 'FAILED', 'CANCELLED', 'SKIPPED')",
        "OR UPPER(TRIM(reported_by)) = 'INFERRED'"
      )
    ))
  }, write = FALSE)
}

S7::method(tracking_cascade, class_tracking_sqlite) <- function(
  backend, row_id
) {
  .tracking_with_transaction(
    backend,
    function(connection) .tracking_cascade_connection(connection, row_id)
  )
}

S7::method(tracking_reconcile, class_tracking_backend) <- function(
  backend, dry_run = TRUE, ...
) {
  cli::cli_abort(
    "Tracking reconciliation is not implemented yet.",
    call = rlang::caller_call()
  )
}
