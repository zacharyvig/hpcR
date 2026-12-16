#' Launch a local or scheduled job
#'
#' @description This low-level interface launches a process with
#' \pkg{processx} and returns the job ID or PID.
#'
#' @details Local jobs write to separate temporary output files. Scheduler
#' clients must acknowledge a single job ID.
#'
#' @param input A character string. Either the path to a script to execute or
#' a single line command.
#' @param input_type A character string. Either "script" or "command" to
#' indicate whether the input is a script path or a one-liner command.
#' @param where A character string. Either "local" or "hpc" to indicate whether
#' to submit the job to a HPC scheduler or run locally.
#' @param push_command A character string. The command to call to push the
#' script/command
#' @param scheduler_arguments A character vector of scheduler arguments.
#' @param fail_on_error If \code{TRUE}, fails when an error occurs. Otherwise,
#' just a warning is thrown.
#' @param echo Logical. If \code{TRUE}, prints final command to console.
#'
#' @return A character string of the job ID (for HPC submission) or process ID
#' (for local submission). If submission fails, returns \code{NULL}.
#'
#' @examplesIf interactive() && nzchar(Sys.which("sbatch"))
#' invoke_system(input = "my_script.R", input_type = "script", where = "hpc")
#'
#' @name invoke_system
#' @export
invoke_system <- function(
  input,
  input_type = c("script", "command"),
  where = c("local", "hpc"),
  push_command = "sh",
  scheduler_arguments = NULL,
  fail_on_error = FALSE,
  echo = FALSE
) {

  input_type <- match.arg(input_type)
  if (input_type == "command") input_type <- "oneliner"
  where <- match.arg(where)

  # validate arguments
  checkmate::assert_character(input, len = 1)
  checkmate::assert_character(push_command, len = 1)
  checkmate::assert_character(scheduler_arguments, null.ok = TRUE)
  checkmate::assert_flag(fail_on_error)
  checkmate::assert_flag(echo)

  invoke_function <- switch(
    where,
    "local" = .invoke_system_local,
    "hpc" = .invoke_system_hpc
  )

  if (where == "hpc") scheduler_arguments <- .scheduler_tokens(scheduler_arguments)
  job_id <- invoke_function(
    input = input,
    input_type = input_type,
    push_command = push_command,
    scheduler_arguments = scheduler_arguments,
    fail_on_error = fail_on_error,
    echo = echo
  )

  return(job_id)

}

# Keep a handle to each child so a short job's exit status survives its PID.
# Replace handles with scalar results once reaped.
.local_jobs <- new.env(parent = emptyenv())

.local_state <- function(id) {
  job <- .local_jobs[[id]]
  if (is.null(job)) return(NA_character_)
  if (is.character(job)) return(job)
  code <- job$get_exit_status()
  if (is.null(code)) return("RUNNING")
  state <- if (isTRUE(code == 0L)) "COMPLETED" else "FAILED"
  .local_jobs[[id]] <- state
  state
}

.submission_error <- function(message, fail_on_error) {
  if (fail_on_error) cli::cli_abort("{message}")
  cli::cli_warn("{message}")
  NULL
}

# Launch without a PID file or polling race. cleanup = FALSE lets submitted
# work continue if the submitting session exits.
.invoke_system_local <- function(
  input, input_type = c("script", "oneliner"), push_command = "sh",
  scheduler_arguments = NULL, fail_on_error = FALSE, echo = FALSE,
  env_variables = NULL
) {
  .assert_local_supported()
  input_type <- match.arg(input_type)
  args <- if (input_type == "script") {
    c(strsplit(push_command, "[[:space:]]+")[[1L]], input)
  } else {
    c("sh", "-c", input)
  }
  if (length(scheduler_arguments)) {
    args <- c("env", .scheduler_tokens(scheduler_arguments), args)
  }
  if (echo) cat(paste(shQuote(args), collapse = " "), "\n")
  job <- tryCatch(
    processx::process$new(
      args[[1L]], args[-1L], env = .child_env(env_variables), cleanup = FALSE,
      stdout = tempfile("hpcr-out-"), stderr = tempfile("hpcr-err-")
    ),
    error = identity
  )
  if (inherits(job, "error")) {
    return(.submission_error(conditionMessage(job), fail_on_error))
  }
  id <- as.character(job$get_pid())
  .local_jobs[[id]] <- job
  id
}

# Pass literal values only to the child. Forward existing values for NA.
.child_env <- function(values, command = NULL, args = NULL) {
  values <- values[!is.na(values)]
  if (!identical(command, "sbatch")) {
    return(if (length(values)) c("current", values))
  }

  # Keep site defaults except where they can override hpcR's submission
  # controls or conflict with an explicit memory request.
  exclude <- c("SBATCH_WAIT", "SBATCH_EXPORT", "SBATCH_DEPENDENCY")
  if (any(grepl("^--mem(-per-(cpu|gpu))?(=|$)", args))) {
    exclude <- c(exclude, "SBATCH_MEM_PER_CPU", "SBATCH_MEM_PER_GPU", "SBATCH_MEM_PER_NODE")
  }
  env <- Sys.getenv()
  env[names(values)] <- values
  env[!names(env) %in% exclude]
}

# Adapted from BrainGnomes parse_job_submission_id(). A diagnostic or
# multiple different IDs cannot establish which job to depend on.
.submission_id <- function(lines, command) {
  lines <- trimws(lines)
  if (command == "sbatch") {
    lines <- sub("^Submitted batch job[[:space:]]+", "", lines)
    lines <- sub(";[A-Za-z0-9_.-]+$", "", lines)
    valid <- grepl("^[0-9]+$", lines)
  } else if (command == "qsub") {
    valid <- grepl("^[0-9]+(\\[[0-9]*\\])?([.][A-Za-z0-9_-]+)*$", lines)
  } else {
    valid <- nzchar(lines)
  }
  ids <- unique(lines[valid])
  if (length(ids) == 1L) ids[[1L]]
}

.invoke_system_hpc <- function(
  input, input_type = c("script", "oneliner"), push_command = "sbatch",
  scheduler_arguments = NULL, fail_on_error = FALSE, echo = FALSE,
  env_variables = NULL
) {
  input_type <- match.arg(input_type)
  command <- basename(push_command)
  args <- as.character(scheduler_arguments)
  stdin <- NULL
  if (input_type == "oneliner" && command == "qsub") {
    stdin <- tempfile("hpcr-qsub-")
    on.exit(unlink(stdin))
    writeLines(input, stdin)
  } else if (input_type == "oneliner" && command == "sbatch") {
    args <- c(args, paste0("--wrap=", input))
  } else {
    args <- c(args, input)
  }

  if (echo) cat(push_command, paste(shQuote(args), collapse = " "), "\n")
  result <- tryCatch(
    processx::run(
      push_command, args, stdin = stdin, error_on_status = FALSE,
      env = .child_env(env_variables, command, args)
    ),
    error = identity
  )
  if (inherits(result, "error")) {
    return(.submission_error(conditionMessage(result), fail_on_error))
  }
  id <- .submission_id(strsplit(result$stdout, "\n", fixed = TRUE)[[1L]], command)
  if (!isTRUE(result$status == 0L) || is.null(id)) {
    message <- paste0(
      "Submission unconfirmed (", command, " exit ", result$status, "). ",
      if (length(id)) paste0("Reported ID ", id, ". ") else "No unique job ID. ",
      "Check the scheduler before retrying. ", trimws(result$stderr)
    )
    return(.submission_error(message, fail_on_error))
  }
  id
}
