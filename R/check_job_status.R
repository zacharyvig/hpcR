#' Check the status of a job running on an HPC or locally
#'
#' @description Query local processes, Slurm accounting or TORQUE/PBS.
#'
#' @details {
#' Slurm queries use \code{sacct} in batches of up to 200 IDs. An array
#' parent summarizes observed tasks, ignoring job steps. An active or
#' unknown task keeps the array from reporting a terminal result. Query
#' a specific task with an ID such as \code{"123_4"}. With
#' \code{standardize_output = FALSE}, aggregate rows show standardized
#' states and counts in \code{QueryDetail}. TORQUE queries use \code{qstat}
#' and fall back to \code{tracejob} for expired records.
#'
#' Local jobs launched in this R session use process handles and real exit
#' codes. Other PIDs rely on \code{ps} on Unix-like systems. An absent
#' external PID is assumed to have finished successfully.
#'
#' The \code{control} argument can include additional, scheduler-specific
#' arguments as a named list:
#' \describe{
#'    \item{\code{query_timeout}}{Maximum seconds per Slurm query (default 15).}
#'    \item{\code{columns}}{
#'      A character vector of scheduler-specific columns to include in
#'      the output. The default for Slurm is \code{c("jobid", "submit",
#'      "timelimit", "start", "end", "state")} and the default for local is
#'      \code{c("user", "pid", "state", "time", "etime", "\%cpu", "\%mem",
#'      "comm", "xstat")}
#'    }
#'  }
#' }
#'
#' @param job_ids A character vector of job IDs (Slurm/TORQUE) or
#' process IDS (local) to query.
#' @param user Optional username used to filter processes
#' by owner.
#' @param scheduler_name Which scheduler to use for status query. Options are
#' 'torque' and 'qsub' (aliases), 'slurm' and 'sbatch' (aliases), and 'local'
#' or 'sh' (aliases).
#' @param standardize_output Logical. If \code{TRUE}, will return standardized
#' values in the status column (e.g., "COMPLETED", "FAILED", etc.). Otherwise,
#' returns raw statuses depending on the scheduler. Default: \code{TRUE}.
#' @param control A list of additional, scheduler-specific arguments. See
#' Details.
#' @param .call The calling environment, used for error messages.
#'
#' @return A character vector of states named by ID, or a data frame if
#' \code{standardize_output = FALSE}. A failed query yields \code{UNAVAILABLE}.
#' A successful query with no matching scheduler record yields \code{MISSING}.
#'
#' @examplesIf interactive() && nzchar(Sys.which("sacct"))
#' check_job_status(scheduler = "slurm", job_ids = "16346781")
#'
#' @name check_job_status
#' @export
check_job_status <- function(
  job_ids = NULL,
  user = NULL,
  scheduler_name = get_supported_schedulers(),
  standardize_output = TRUE,
  control = NULL,
  .call = rlang::caller_env()
) {

  job_ids <- .job_obj_guard(job_ids, "check_job_status")

  scheduler_name <- match.arg(scheduler_name)
  scheduler_name <- standardize_scheduler_name(scheduler_name)

  # validate input
  checkmate::assert_character(job_ids, min.len = 1, min.chars = 1, any.missing = FALSE, null.ok = TRUE)
  checkmate::assert_string(user, null.ok = TRUE)
  checkmate::assert_flag(standardize_output)
  checkmate::assert_list(control, null.ok = TRUE)
  if (checkmate::test_true(is.null(job_ids) && is.null(user))) {
    cli::cli_abort(
      "Must specify {.code job_ids}, {.code user}, or both"
    )
  }

  out <- .check_job_status(
    job_ids = job_ids,
    user = user,
    scheduler_name = scheduler_name,
    standardize_output = standardize_output,
    control = control,
    .call = rlang::caller_env()
  )

  out
}


#' Internal check_job_status function
#' @noRd
.check_job_status <- function(
  job_ids = NULL,
  user = NULL,
  scheduler_name = NULL,
  standardize_output = TRUE,
  columns = NULL,
  control = NULL,
  .call = rlang::caller_env()
) {

  check_status_function <- switch(
    scheduler_name,
    "slurm" = .check_job_status_slurm,
    "torque" = .check_job_status_torque,
    "local" = .check_job_status_local,
    cli::cli_abort(
      "Unsupported scheduler: {scheduler_name}", .internal = TRUE
    )
  )

  # check control arguments
  if (length(control) > 0) {
    unknown_args <- setdiff(
      names(control), methods::formalArgs(check_status_function)
    )
    if (length(unknown_args) > 0) {
      cli::cli_warn(
        "Ignoring control arguments: {unknown_args}",
        call = .call
      )
    }
  }

  out <- rlang::exec(
    check_status_function,
    job_ids = job_ids,
    user = user,
    standardize_output = standardize_output,
    .call = .call,
    !!!control
  )

  out

}


#' @rdname hpcR_utils
#' @export
get_default_status_columns <- function(
  scheduler_name = c("slurm", "torque", "local")
) {
  scheduler_name <- match.arg(scheduler_name)
  if (identical(scheduler_name, "torque")) {
    cli::cli_abort(
      "TORQUE does not support column selection in job status queries",
      .internal = TRUE
    )
  }
  switch(
    scheduler_name,
    "slurm" = c(
      "jobid", "submit", "timelimit", "start", "end", "state"
    ),
    "local" = c(
      "user", "pid", "state", "time", "etime", "%cpu", "%mem", "comm", "xstat"
    )
  )
}

# Bound scheduler client calls, keeping failures distinct from empty results.
.scheduler_query <- function(command, args, timeout = 15, env = NULL) {
  result <- tryCatch(
    processx::run(command, args, timeout = timeout, env = env, error_on_status = FALSE),
    error = identity
  )
  if (inherits(result, "error")) {
    return(structure(conditionMessage(result), status = 1L))
  }
  if (!isTRUE(result$status == 0L)) {
    return(structure(c(result$stderr, result$stdout), status = result$status))
  }
  strsplit(result$stdout, "\n", fixed = TRUE)[[1L]]
}

#' Query Slurm accounting in bounded batches, preserving request order.
#' @noRd
.check_job_status_slurm <- function(
  job_ids = NULL,
  user = NULL,
  standardize_output = TRUE,
  columns = get_default_status_columns("slurm"),
  query_timeout = 15,
  .task_history = NULL,
  .call = rlang::caller_env(),
  ...
) {
  checkmate::assert_number(query_timeout, lower = 0.1, finite = TRUE)
  columns <- tolower(columns)
  checkmate::assert_subset(columns, get_default_status_columns("slurm"))
  checkmate::assert_true(all(c("jobid", "state") %in% columns))
  columns[columns == "jobid"] <- "jobid%100"
  columns[columns == "state"] <- "state%40"
  args <- c("--array", "-X", "-P", "-o", paste(columns, collapse = ","))
  if (!is.null(user)) args <- c(args, "-u", user)

  query <- function(ids) {
    if (length(ids)) args <- c(args, "-j", paste(unique(ids), collapse = ","))
    lines <- .scheduler_query(
      "sacct", args, timeout = query_timeout,
      env = c("current", SLURM_TIME_FORMAT = "standard")
    )
    if (!is.null(attr(lines, "status"))) stop("sacct query failed")
    lines <- lines[nzchar(trimws(lines))]
    if (!length(lines)) {
      records <- data.frame(JobID = character(), State = character())
    } else {
      records <- utils::read.table(
        text = lines, header = TRUE, sep = "|", quote = "", comment.char = "",
        colClasses = "character", strip.white = TRUE, row.names = NULL
      )
      if (!all(c("JobID", "State") %in% names(records)) ||
          "row.names" %in% names(records) || anyNA(records$JobID)) {
        stop("Malformed sacct output")
      }
    }
    .aggregate_slurm(records, ids, .task_history)
  }

  batches <- if (is.null(job_ids)) list(NULL) else {
    split(job_ids, ceiling(seq_along(job_ids) / 200))
  }
  results <- lapply(batches, function(ids) {
    tryCatch(query(ids), error = function(e) {
      cli::cli_warn("Slurm accounting unavailable. {conditionMessage(e)}", call = .call)
      data.frame(JobID = if (is.null(ids)) NA_character_ else ids, State = "UNAVAILABLE")
    })
  })
  out <- as.data.frame(data.table::rbindlist(results, use.names = TRUE, fill = TRUE))
  if (standardize_output) .standardize_statuses(out, "slurm") else out
}

# Adapted from BrainGnomes aggregate_slurm_job_status(). An allocation
# waits for every observed task, including after another task has failed.
.aggregate_slurm <- function(records, ids, task_history = NULL) {
  records <- records[!grepl("[.]", records$JobID), , drop = FALSE]
  parent <- sub("_[0-9]+$", "", records$JobID)
  if (is.null(ids)) ids <- unique(parent)
  if (!length(ids)) return(records[FALSE, , drop = FALSE])
  tasks <- which(parent != records$JobID)
  arrays <- split(tasks, parent[tasks])
  result <- records[match(ids, records$JobID), , drop = FALSE]
  result$JobID <- ids
  result$State[is.na(result$State) | !nzchar(result$State)] <- "MISSING"
  result$QueryDetail <- NA_character_
  precedence <- c("RUNNING", "QUEUED", "SUSPENDED", "UNAVAILABLE", "MISSING",
                  "UNKNOWN", "FAILED", "CANCELLED", "COMPLETED")
  for (i in seq_along(ids)) {
    id <- ids[[i]]
    previous <- task_history[[id]]
    if (is.null(arrays[[id]])) {
      # A terminal parent settles unfinished tasks, but cannot erase a
      # specific task failure when the individual rows have expired.
      if (length(previous) && .standardize_statuses(result[i, ], "slurm") == "COMPLETED") {
        failures <- intersect(c("FAILED", "CANCELLED"), previous)
        if (length(failures)) result$State[i] <- failures[[1L]]
      }
      next
    }
    observed <- records[arrays[[id]], , drop = FALSE]
    states <- .standardize_statuses(observed, "slurm")
    if (!is.null(task_history)) {
      # Fresh evidence wins on requeue. Absent terminal tasks keep their
      # outcome, while an absent unfinished task remains unresolved.
      absent <- previous[!names(previous) %in% names(states)]
      absent[!absent %in% c("COMPLETED", "CANCELLED", "FAILED")] <- "MISSING"
      states <- c(states, absent)
      task_history[[id]] <- states
    }
    counts <- table(states)
    result[i, ] <- NA_character_
    result$JobID[i] <- ids[[i]]
    result$State[i] <- precedence[precedence %in% states][[1L]]
    result$QueryDetail[i] <- paste(names(counts), as.integer(counts), sep = "=", collapse = ", ")
    # Task-specific fields are not properties of the entire array.
    for (column in intersect(c("Submit", "Start", "End"), names(records))) {
      times <- observed[[column]]
      known <- !is.na(times) & nzchar(times) & !times %in% c("Unknown", "None")
      if (column == "End") {
        if (all(known) && all(states %in% c("COMPLETED", "CANCELLED", "FAILED"))) {
          result[[column]][i] <- max(times)
        }
      } else if (any(known)) {
        result[[column]][i] <- min(times[known])
      }
    }
  }
  result
}

.check_job_status_torque <- function(
  job_ids = NULL,
  user = NULL,
  standardize_output = TRUE,
  .call = rlang::caller_env(),
  ...
) {

  if (is.null(job_ids)) {
    cli::cli_abort(
      "TORQUE status checks require {.code job_ids}",
      call = .call
    )
  }

  state_df <- do.call(
    rbind,
    lapply(job_ids, .resolve_torque_job_status)
  )

  out <- if (standardize_output) {
    .standardize_statuses(state_df, "torque")
  } else {
    state_df
  }

  #job_state <- sub(".*job_state = ([A-z]).*", "\\1", res, perl = TRUE)

  out
}

#' Internal command wrapper for TORQUE qstat.
#' @noRd
.torque_qstat_full <- function(job_id) {
  .scheduler_query("qstat", c("-f", job_id))
}

.torque_tracejob <- function(job_id) {
  .scheduler_query("tracejob", job_id)
}

.resolve_torque_job_status <- function(job_id) {
  qstat_output <- .torque_qstat_full(job_id)
  if (.status_command_succeeded(qstat_output)) {
    qstat_state <- .parse_torque_qstat_output(qstat_output)
    if (!identical(qstat_state, "UNKNOWN") ||
        any(grepl("^\\s*job_state\\s*=", qstat_output))) {
      return(
        data.frame(JobID = job_id, State = qstat_state, stringsAsFactors = FALSE)
      )
    }
  }

  # A controller outage is not evidence that the job has expired.
  if (!is.null(attr(qstat_output, "status")) &&
      !any(grepl("unknown job|job .*not found", qstat_output, ignore.case = TRUE))) {
    return(data.frame(JobID = job_id, State = "UNAVAILABLE"))
  }
  trace_output <- .torque_tracejob(job_id)
  trace_state <- if (.status_command_succeeded(trace_output)) {
    .parse_torque_tracejob_output(trace_output)
  } else {
    "MISSING"
  }
  data.frame(JobID = job_id, State = trace_state, stringsAsFactors = FALSE)
}

#' Check whether a scheduler status command returned usable output.
#' @noRd
.status_command_succeeded <- function(result) {
  is.null(attr(result, "status")) && length(result) > 0L
}

#' Parse qstat -f output into hpcR's standardized states.
#' @noRd
.parse_torque_qstat_output <- function(output) {
  output <- paste(output, collapse = "\n")
  job_state <- .parse_torque_field(output, "job_state")
  exit_status <- .parse_torque_field(output, "exit_status")
  if (identical(job_state, character(0))) return("UNKNOWN")

  state_map <- c(
    Q = "QUEUED",
    W = "QUEUED",
    H = "QUEUED",
    B = "RUNNING",
    R = "RUNNING",
    E = "RUNNING",
    S = "SUSPENDED",
    T = "SUSPENDED"
  )
  if (job_state %in% names(state_map)) {
    return(unname(state_map[[job_state]]))
  }
  # A requeued job can retain historical cancellation or exit information.
  comment <- grep("^\\s*comment\\s*=", strsplit(output, "\n")[[1L]], value = TRUE)
  if (any(.has_torque_cancel_evidence(comment))) return("CANCELLED")
  if (job_state %in% c("C", "F")) {
    return(.map_torque_exit_status(exit_status))
  }
  "UNKNOWN"
}

#' Parse tracejob output into hpcR's standardized states.
#' @noRd
.parse_torque_tracejob_output <- function(output) {
  output <- paste(output, collapse = "\n")
  if (.has_torque_cancel_evidence(output)) return("CANCELLED")

  exit_status <- .parse_torque_field(output, "exit_status")
  if (!identical(exit_status, character(0))) {
    return(.map_torque_exit_status(exit_status))
  }

  "MISSING"
}

#' Extract a simple field assignment from TORQUE status output.
#' @noRd
.parse_torque_field <- function(output, field) {
  lines <- unlist(strsplit(output, "\n", fixed = TRUE))
  pattern <- paste0("^\\s*", field, "\\s*=\\s*([^\\s]+).*$")
  matched <- grep(pattern, lines, perl = TRUE, ignore.case = TRUE, value = TRUE)
  if (!length(matched)) {
    return(character(0))
  }
  sub(pattern, "\\1", matched[[1]], perl = TRUE, ignore.case = TRUE)
}

#' Detect cancellation evidence in TORQUE status/accounting output.
#' @noRd
.has_torque_cancel_evidence <- function(output) {
  grepl("cancel|deleted|removed|qdel", output, ignore.case = TRUE)
}

#' Map TORQUE terminal exit status to hpcR's standardized states.
#' @noRd
.map_torque_exit_status <- function(exit_status) {
  if (identical(exit_status, character(0))) return("UNKNOWN")
  exit_status <- suppressWarnings(as.integer(exit_status))
  if (is.na(exit_status)) return("UNKNOWN")
  if (identical(exit_status, 0L)) "COMPLETED" else "FAILED"
}


#' Internal function to check job status for local jobs
#' @noRd
.check_job_status_local <- function(
  job_ids = NULL,
  user = NULL,
  standardize_output = TRUE,
  columns = get_default_status_columns("local"),
  .call = rlang::caller_env(),
  ...
) {

  # make sure local OS is supported
  .assert_local_supported()

  # A process launched here has a real exit status, even if ps already
  # forgot the PID or is inaccessible on this machine.
  local <- vapply(job_ids, .local_state, character(1), USE.NAMES = FALSE)
  if (standardize_output && length(local) && !anyNA(local)) {
    names(local) <- job_ids
    return(local)
  }

  if (length(job_ids)) {
    job_ids <- utils::type.convert(job_ids, as.is = TRUE)
    checkmate::assert_integerish(job_ids)
  }

  build_arg <- function(obj, directive) {
    if (!is.null(obj)) {
      paste(directive, paste(obj, collapse = ","))
    } else {
      ""
    }
  }

  job_id_string <- build_arg(job_ids, "-p")
  user_string <- build_arg(if (length(user)) shQuote(user), "-u")

  columns <- tolower(columns)
  checkmate::assert_subset(columns, get_default_status_columns("local"))
  checkmate::assert_true(all(c("pid", "state") %in% columns))
  # xstat is unavailable on some Unix systems. Standardized queries
  # need only two fields and avoid parsing commands that contain spaces.
  if (standardize_output) columns <- c("pid", "state")
  ps_format <- paste(columns, collapse = ",")

  result <- suppressWarnings(
    system2(
      "ps", args = paste(job_id_string, user_string, "-o", ps_format),
      stdout = TRUE, stderr = FALSE
    )
  )

  # Need to trap missing processes and header-only output to avoid parser
  # failures. For local jobs, absence from ps means the process has finished.
  ps_failed <- !is.null(attr(result, "status")) && attr(result, "status") != 0
  if (ps_failed || length(result) <= 1L) {
    df <- .empty_local_status_table(job_ids, columns)
  } else {
    # fread and any other parsing can break down with consecutive spaces in
    # body of output. This happens with lstart and start, avoid these for now.
    # header <- gregexpr("\\b", result[1], perl = T)
    # l2 <- gregexpr("\\b", result[2], perl=T)
    df <- data.table::fread(text = result, data.table = FALSE)
  }

  # fix difference in column naming between FreeBSD and *nux
  # (make all like FreeBSD)
  data.table::setnames(
    df, c("S", "COMMAND"), c("STAT", "COMM"), skip_absent = TRUE
  )

  if (is.null(job_ids)) {
    merged_df <- df
  } else {
    # Build full job ID frame, filling in missing jobs (completed/killed)
    base_df <- data.frame(PID = as.integer(job_ids), stringsAsFactors = FALSE)
    merged_df <- as.data.frame(df)[match(base_df$PID, df$PID), , drop = FALSE]
    merged_df$PID <- base_df$PID
  }

  # Replace missing STAT values with "C", i.e., assume missing jobs have
  # completed
  if ("STAT" %in% names(merged_df)) {
    merged_df$STAT <- substr(merged_df$STAT, 1, 1)
    merged_df$STAT[is.na(merged_df$STAT)] <- "C"
  } else {
    merged_df$STAT <- rep("C", nrow(merged_df))
  }

  known <- local[match(merged_df$PID, job_ids)]
  merged_df$STAT[known %in% "FAILED"] <- "X"
  merged_df$STAT[known %in% "COMPLETED"] <- "C"
  merged_df$STAT[known %in% "RUNNING" & merged_df$STAT == "C"] <- "R"

  out <- if (standardize_output) {
    .standardize_statuses(merged_df, "local")
  } else {
    merged_df
  }

  out
}

#' Build an empty local status table for PIDs absent from ps output.
#' @noRd
.empty_local_status_table <- function(job_ids, columns) {
  column_names <- vapply(
    columns,
    function(column) {
      switch(
        column,
        "user" = "USER",
        "pid" = "PID",
        "state" = "STAT",
        "time" = "TIME",
        "etime" = "ELAPSED",
        "%cpu" = "%CPU",
        "%mem" = "%MEM",
        "comm" = "COMM",
        "xstat" = "XSTAT",
        toupper(column)
      )
    },
    character(1)
  )

  df <- data.frame(
    matrix(NA, nrow = length(job_ids), ncol = length(column_names))
  )
  names(df) <- column_names
  if ("PID" %in% names(df)) {
    df$PID <- as.integer(job_ids)
  }
  df
}

#' Internal function to throw applicable message based on status
#' @param job_statuses A named vector of job statuses with job IDs as names.
#' @param status_to_check A vector of statuses to check for in `job_statuses`.
#' Note that the function is vectorized.
#' @return A named logical vector indicating which statuses are present in
#' \code{job_statuses} and used to trigger messages.
#' @noRd
.give_status_update <- function(job_statuses, status_to_check) {
  out <- rep(FALSE, length(status_to_check))
  names(out) <- status_to_check
  for (status in status_to_check) {
    if (any(job_statuses == status)) {
      jobs <- names(job_statuses)[job_statuses == status]
      status_message <- switch(
        status,
        "RUNNING" = "still running",
        "QUEUED" = "still queued",
        "SUSPENDED" = "suspended",
        "MISSING" = "missing from scheduler response",
        "UNAVAILABLE" = "unavailable (scheduler query failed)",
        "FAILED" = "failed",
        "CANCELLED" = "cancelled",
        cli::cli_abort(
          "Unsupported status: {status}", .internal = TRUE
        )
      )
      cli::cli_inform(
        "{cli::qty(length(jobs))} Job{?s} {status_message}: {jobs}"
      )
      out[status] <- TRUE
    }
  }
  invisible(out)
}



#' Get standardized status vector from status table
#' @param status_table A data frame status table from `check_job_status()`
#' @param scheduler_name The scheduler used to submit jobs
#' @return A character vector of standardized job statuses to be used in
#' `wait_for_job()`.
#' @noRd
.standardize_statuses <- function(status_table, scheduler_name) {
  if (scheduler_name %in% c("slurm", "sbatch")) {
    if (!checkmate::test_subset("State", names(status_table))) {
      cli::cli_abort(
        paste("Expected column 'State' not found in status table returned by",
              "check_job_status() for scheduler {scheduler_name}."),
        .internal = TRUE
      )
    }
    raw <- sub("[+[:space:]].*$", "", toupper(trimws(status_table$State)))
    raw[is.na(raw) | !nzchar(raw)] <- "MISSING"
    state <- vapply(
      raw,
      function(x) {
        switch(
          x,
          "BOOT_FAIL" = "FAILED",
          "CANCELLED" = "CANCELLED",
          "COMPLETED" = "COMPLETED",
          "DEADLINE" = "FAILED",
          "FAILED" = "FAILED",
          "NODE_FAIL" = "FAILED",
          "OUT_OF_MEMORY" = "FAILED",
          "QUEUED" = "QUEUED",
          "CONFIGURING" = "QUEUED",
          "RESIZING" = "QUEUED",
          "COMPLETING" = "RUNNING",
          "STOPPED" = "SUSPENDED",
          "PENDING" = "QUEUED",
          "PREEMPTED" = "FAILED",
          "RUNNING" = "RUNNING",
          "REQUEUED" = "QUEUED",
          "REVOKED" = "FAILED",
          "SUSPENDED" = "SUSPENDED",
          "TIMEOUT" = "FAILED",
          "MISSING" = "MISSING", # scheduler has not registered the job
          "UNAVAILABLE" = "UNAVAILABLE", # scheduler query itself failed
          "UNKNOWN"
        )
      },
      character(1)
    )
  } else if (scheduler_name %in% c("sh", "local")) {
    if (!checkmate::test_subset("STAT", names(status_table))) {
      cli::cli_abort(
        paste("Expected column 'STAT' not found in status table returned by",
              "check_job_status() for scheduler {scheduler_name}."),
        .internal = TRUE
      )
    }
    state <- vapply(
      status_table$STAT,
      function(x) {
        switch(
          x,
          "C" = "COMPLETED",
          "D" = "RUNNING",
          "I" = "RUNNING", # idle/sleeping
          "R" = "RUNNING",
          "S" = "RUNNING", # sleeping
          "T" = "SUSPENDED",
          "U" = "RUNNING",
          "X" = "FAILED",
          "Z" = "FAILED", # zombie
          "UNKNOWN"
        )
      },
      character(1)
    )
  } else if (scheduler_name %in% c("torque", "qsub")) {
    if (!checkmate::test_subset("State", names(status_table))) {
      cli::cli_abort(
        paste("Expected column 'State' not found in status table returned by",
              "check_job_status() for scheduler {scheduler_name}."),
        .internal = TRUE
      )
    }
    state <- status_table$State
  } else {
    cli::cli_abort(
      "Unsupported scheduler: {scheduler_name}", .internal = TRUE
    )
  }
  ids <- if (scheduler_name %in% c("sh", "local")) status_table$PID else status_table$JobID
  if (length(ids)) names(state) <- as.character(ids)
  state
}
