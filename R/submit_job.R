#' Submit a script or command to a high-performance cluster using a scheduler
#'
#' @description  \code{submit_job} submits a single script or a single command
#' to a high-performance cluster (HPC) using a specified scheduler (TORQUE,
#' Slurm) or locally.
#'
#' @details The \code{control} argument can include additional, scheduler-
#' specific arguments as a named list:
#' \describe{
#'    \item{\code{export_all}}{
#'    (For TORQUE or Slurm schedulers) Whether to export all environment
#'    variables to the compute node at runtime. Default: FALSE
#'    }
#'    \item{\code{scheduler_arguments}}{
#'    An optional character vector of arguments to be included in
#'    the scheduling command. Quote spaces inside an option string or pass
#'    a separate value element, e.g. \code{c("--comment", "two words")}.
#'    Use \code{upstream} and \code{env_variables} for dependencies and
#'    exports. Options that suppress IDs or block submission are rejected.
#'    Later Slurm settings override earlier job names, node and task counts,
#'    time, memory, partition, account and array specifications. Slurm
#'    submission ignores inherited SBATCH_WAIT, SBATCH_EXPORT and
#'    SBATCH_DEPENDENCY settings in the scheduler client.
#'    With Slurm dependencies, hpcR adds \code{--kill-on-invalid-dep=yes}
#'    unless explicitly overridden with \code{--kill-on-invalid-dep=no}.
#'    }
#'    \item{\code{wait_signal}}{
#'    (For TORQUE or Slurm schedulers) The signal that should
#'    specify the upstream dependency condition. Default: 'afterok'
#'    }
#'    \item{\code{repolling_interval}}{
#'    (For local jobs) The number of seconds to wait
#'    before rechecking job status. Default: 60
#'    }
#'    \item{\code{max_wait}}{
#'    How long to wait on the job before giving up, in seconds.
#'    Default: 24 hours (86,400 seconds)}
#' }
#'
#' @param input A path to a script that should be executed by the scheduler or a
#' single command to be run. In the case of conflicts, the directives passed
#' with \code{scheduler_arguments} will take precedence. Required.
#' @param input_type Character. Either 'script' or 'oneliner' to indicate
#' whether the input is a script or a single line command. Default: 'script'
#' @param scheduler_name Which scheduler to use for job submission. Options are
#' 'torque', 'slurm', 'local', 'sbatch', 'qsub', and 'sh'. The terms 'qsub' and
#' 'torque' are aliases (where 'torque' submits via the qsub command). Likewise
#' for 'sbatch' and 'slurm'. The scheduler 'sh' (alias, 'local') does not submit
#' to any scheduler at all, but instead executes the command immediately via sh.
#' Default: 'slurm'
#' @param fail_on_error Whether to stop execution of the script (\code{TRUE}),
#' or issue a warning (\code{FALSE}) if the job submission fails. Default:
#' FALSE (i.e., issue a warning).
#' @param upstream An optional character string of jobs or process ids that
#' should complete before this job is executed. A failed local upstream job
#' prevents the dependent job from starting.
#' @param env_variables An optional named character vector containing
#' environment variables and their values to be passed to the \code{script} at
#' execution time. This is handled by the '-v' directive on TORQUE clusters and
#' by '--export' on Slurm clusters. The names of this vector are the environment
#' variable names and the values of the vector are the environment variable
#' values to be passed in. If you want to propagate the current value of an
#' environment variable to the compute node at runtime, use NA as the value of
#' the element in \code{env_variables}. See examples.
#' @param echo Whether to echo the job submission command to the terminal at the
#' time it is scheduled. Environment values are omitted. Default: \code{FALSE}
#' @param control A list of additional, scheduler-specific arguments. See
#' details.
#'
#' @return A character string containing the job ID of the scheduled job.
#' If submission is unconfirmed, returns \code{NULL} with a warning or throws
#' an error if \code{fail_on_error = TRUE}. Check the queue before retrying.
#'
#' @examplesIf interactive() && nzchar(Sys.which("sbatch"))
#' job_id <- submit_job(input = "my_script.R", scheduler_name = "slurm")
#' @name submit_job
#' @export
submit_job  <- function(
  input,
  input_type = c("script", "oneliner"),
  scheduler_name = get_supported_schedulers(),
  fail_on_error = FALSE,
  upstream = NULL,
  env_variables = NULL,
  echo = FALSE,
  control = list()
) {

  input <- .job_obj_guard(input, "submit_job", alt_fn = "submit")

  input_type <- match.arg(input_type)
  scheduler_name <- match.arg(scheduler_name)
  scheduler_name <- standardize_scheduler_name(scheduler_name)

  # validate arguments
  checkmate::assert_string(input)
  checkmate::assert_string(scheduler_name)
  checkmate::assert_flag(fail_on_error)
  checkmate::assert_character(upstream, null.ok = TRUE)
  checkmate::assert_character(env_variables, null.ok = TRUE)
  checkmate::assert_list(control, null.ok = TRUE)

  out <- rlang::exec(
    .submit_job,
    input = input,
    input_type = input_type,
    fail_on_error = fail_on_error,
    upstream = upstream,
    env_variables = env_variables,
    echo = echo,
    scheduler_name = scheduler_name,
    control = control,
    .call = rlang::caller_call()
  )

  out
}

#' Internal function to dispatch to correct submission function
#' @noRd
.submit_job <- function(
  input,
  input_type = c("script", "oneliner"),
  scheduler_name,
  fail_on_error = FALSE,
  upstream = NULL,
  env_variables = NULL,
  echo = FALSE,
  control = list(),
  .call = rlang::caller_call()
) {

  if (length(env_variables)) {
    keys <- names(env_variables)
    if (is.null(keys) || anyDuplicated(keys) ||
        !all(grepl("^[A-Za-z_][A-Za-z0-9_]*$", keys))) {
      cli::cli_abort("Supply unique environment variable names.", call = .call)
    }
  }

  # get submit function
  submit_function <- switch(
    scheduler_name,
    "local" = .submit_to_local,
    .submit_to_hpc
  )

  # check control arguments
  if (length(control) > 0) {
    unknown_args <- setdiff(
      names(control), methods::formalArgs(submit_function)
    )
    if (length(unknown_args) > 0) {
      cli::cli_warn("Ignoring control arguments: {unknown_args}", call = .call)
    }
  }

  out <- rlang::exec(
    submit_function,
    input = input,
    input_type = input_type,
    fail_on_error = fail_on_error,
    upstream = upstream,
    env_variables = env_variables,
    echo = echo,
    scheduler_name = scheduler_name,
    .call = .call,
    !!!control
  )

  out
}


#' Internal function to submit a job to HPC scheduler
#' @noRd
.submit_to_hpc <- function(
  input,
  input_type,
  scheduler_name,
  fail_on_error,
  upstream,
  env_variables,
  echo = FALSE,
  scheduler_arguments = NULL,
  export_all = FALSE,
  wait_signal = c(
    "afterok", "after", "afterany", "afterburstbuffer",
    "aftercorr", "afternotok"
  ),
  .call = rlang::caller_call(),
  ...
) {

  wait_signal <- match.arg(wait_signal)

  checkmate::assert_character(scheduler_arguments, null.ok = TRUE, any.missing = FALSE)
  checkmate::assert_flag(export_all)
  slurm <- scheduler_name == "slurm"
  push_command <- if (slurm) "sbatch" else "qsub"
  scheduler_arguments <- .scheduler_options(scheduler_arguments, slurm)

  # Forward names, so commas in values (including lists of R packages)
  # never become scheduler delimiters or appear in the echoed command.
  keys <- names(env_variables)
  if (slurm) {
    if (export_all) keys <- c("ALL", keys)
    if (length(keys)) {
      scheduler_arguments <- c(scheduler_arguments, paste0("--export=", paste(keys, collapse = ",")))
    }
  } else {
    if (export_all) scheduler_arguments <- c(scheduler_arguments, "-V")
    if (length(keys)) scheduler_arguments <- c(scheduler_arguments, "-v", paste(keys, collapse = ","))
  }

  if (length(upstream)) {
    checkmate::assert_character(upstream, any.missing = FALSE, min.chars = 1)
    dependency <- paste(c(wait_signal, unique(upstream)), collapse = ":")
    if (slurm) {
      scheduler_arguments <- c(scheduler_arguments, paste0("--dependency=", dependency))
      if (!any(grepl("^--kill-on-invalid-dep(=|$)", scheduler_arguments))) {
        scheduler_arguments <- c(scheduler_arguments, "--kill-on-invalid-dep=yes")
      }
    } else {
      scheduler_arguments <- c(scheduler_arguments, "-W", paste0("depend=", dependency))
    }
  }

  job_id <- .invoke_system_hpc(
    input = input,
    input_type = input_type,
    push_command = push_command,
    env_variables = env_variables,
    scheduler_arguments = scheduler_arguments,
    fail_on_error = fail_on_error,
    echo = echo
  )

  job_id

}

#' Internal function to submit a job to local scheduler
#' @noRd
.submit_to_local <- function(
  input,
  input_type,
  fail_on_error,
  upstream,
  env_variables,
  echo,
  repolling_interval = 60L,
  max_wait = 60 * 60 * 24,
  .call = rlang::caller_call(),
  ...
) {

  # ensure local submission is supported on the current platform
  .assert_local_supported()

  # manually wait for dependencies for local
  if (!is.null(upstream) && length(upstream) > 0) {
    cli::cli_inform(
      c(
        "i" = "Local scheduler requires manually waiting for dependencies.",
        "Waiting for the following jobs to finish: {upstream}"
      ),
      .call = .call
    )
    # wait parameters are validated inside `wait_for_job()`
    succeeded <- wait_for_job(
      upstream, repolling_interval = repolling_interval,
      max_wait = max_wait, scheduler_name = "local"
    )
    if (!succeeded) {
      return(.submission_error("Upstream job failed. Local job was not started.", fail_on_error))
    }
  }

  # if an R script file is provided, execute with Rscript --vanilla
  # TODO: more robustly handle other cases?
  if (grepl(".+\\.R$", input, ignore.case = TRUE)) {
    push_command <- "Rscript --vanilla"
  } else {
    push_command <- "sh"
  }

  # submit job
  job_id <- .invoke_system_local(
    input = input,
    input_type = input_type,
    push_command = push_command,
    env_variables = env_variables,
    fail_on_error = fail_on_error,
    echo = echo
  )

  job_id
}

# Split option strings without shell expansion. A separate value element
# (e.g. c("--comment", "two words")) is already one argument.
.scheduler_tokens <- function(options) {
  split_option <- function(option) {
    if (!startsWith(option, "-") && !startsWith(option, "'") &&
        !startsWith(option, '"')) return(option)
    tokens <- character()
    quote <- ""
    escape <- FALSE
    word <- NULL
    for (ch in strsplit(option, "", fixed = TRUE)[[1L]]) {
      if (escape) {
        word <- paste0(word, ch)
        escape <- FALSE
      } else if (ch == "\\" && quote != "'") {
        escape <- TRUE
      } else if (ch == quote) {
        quote <- ""
      } else if (!nzchar(quote) && ch %in% c("'", '"')) {
        quote <- ch
        if (is.null(word)) word <- ""
      } else if (!nzchar(quote) && grepl("[[:space:]]", ch)) {
        tokens <- c(tokens, word)
        word <- NULL
      } else {
        word <- paste0(word, ch)
      }
    }
    if (escape || nzchar(quote)) cli::cli_abort("Unclosed quote or escape in scheduler arguments.")
    c(tokens, word)
  }
  unname(unlist(lapply(options, split_option), use.names = FALSE))
}

# As in BrainGnomes, the scheduler must submit asynchronously and print
# an ID. hpcR owns dependency and environment transfer options.
.scheduler_options <- function(options, slurm) {
  args <- .scheduler_tokens(options)
  if (slurm) {
    conflict <- grepl(
      "^--(dependency|export|export-file|wrap|quiet|test-only|wait|help|version|usage)(=|$)|^-[dQW]",
      args
    )
  } else {
    conflict <- grepl("^-[vzI]|(^(-W)?|,)(depend|block|interactive)=", args)
  }
  if (any(conflict) || "--" %in% args) {
    cli::cli_abort(paste(
      "Scheduler options conflict with asynchronous submission.",
      "Use upstream and env_variables for dependencies and exports."
    ))
  }
  if (slurm) .merge_slurm_options(args) else args
}

# Resolve the options generated by hpcR and their aliases. Later explicit
# settings win. Preserve unrelated and repeatable options in their original order.
.merge_slurm_options <- function(args) {
  aliases <- c(
    "-N" = "--nodes", "-n" = "--ntasks", "-t" = "--time", "-J" = "--job-name",
    "-p" = "--partition", "-a" = "--array", "-A" = "--account"
  )
  memory <- c("--mem", "--mem-per-cpu", "--mem-per-gpu")
  keys <- c(names(aliases), aliases, memory, "--kill-on-invalid-dep")
  keep <- rep(TRUE, length(args))
  previous <- list()
  i <- 1L
  while (i <= length(args)) {
    token <- args[[i]]
    flag <- if (startsWith(token, "--")) sub("=.*$", "", token) else substr(token, 1, 2)
    if (!flag %in% keys) {
      i <- i + 1L
      next
    }
    last <- i + as.integer(flag == token)
    if (last > length(args) || (last > i && startsWith(args[[last]], "-")) ||
        token == paste0(flag, "=") || !nzchar(args[[last]])) {
      cli::cli_abort("Missing value for scheduler option {.code {flag}}.")
    }
    key <- if (flag %in% names(aliases)) aliases[[flag]] else flag
    if (key %in% memory) key <- "memory"
    keep[previous[[key]]] <- FALSE
    previous[[key]] <- i:last
    i <- last + 1L
  }
  args[keep]
}
