#' Convert a job object to a lighter weight summary object
#' @noRd
.job_to_summary <- function(job) {
  has_lock <- ".locked" %in% S7::prop_names(job)
  if (has_lock) job@.locked <- FALSE
  summary_object <- class_job_summary(
    job_name = job@job_name,
    scheduler_name = job@scheduler@scheduler_name,
    input_value = job@input@input_value,
    input_type = job@input@input_type,
    language = job@input@language,
    job_directory = job@job_directory@path,
    resources = S7::props(job@resources)
  )
  if (has_lock) job@.locked <- TRUE
  return(summary_object)
}

#' Format a job object for printing
#' @noRd
.format_job <- function(job, ...) {
  job_name <- if (length(job@job_name)) job@job_name else "(no name)"
  submitted_id <- job_id(job)
  scheduler_name <- job@scheduler@scheduler_name
  tracking_db <- job@.submission@db
  submitted_at <- job@.submission@submitted_at
  cli::cli_format_method({
    cli::cli_text("<<{.pkg hpcR} Job Object: '{job_name}'>>")
    if (length(scheduler_name)) {
      cli::cli_text("Scheduler: {.val {scheduler_name}}")
    }
    if (length(submitted_id)) {
      if (inherits(submitted_at, "POSIXt") && length(submitted_at)) {
        submitted_time <- format(
          submitted_at,
          format = "%Y-%m-%d %H:%M:%S %Z"
        )
        cli::cli_text("Submitted: {submitted_time}")
      } else {
        cli::cli_text("Submitted")
      }
      cli::cli_text("Submitted with job ID: {.code {submitted_id}}")
    }
    if (length(tracking_db)) {
      cli::cli_text("Tracking database: {.file {tracking_db}}")
    }
  })
}

#' Format a job sequence object for printing
#' @noRd
.format_job_sequence <- function(seq, ...) {
  seq_name <- if (length(seq@sequence_name)) seq@sequence_name else "(no name)"
  submitted_ids <- job_id(seq)
  scheduler_names <- unique(vapply(
    seq@sequence_graph@node_objects,
    function(job) job@scheduler@scheduler_name,
    character(1)
  ))
  tracking_db <- seq@.submission@db
  submitted_at <- seq@.submission@submitted_at
  cli::cli_format_method({
    cli::cli_text("<<{.pkg hpcR} Job Sequence Object: '{seq_name}'>>")
    if (length(scheduler_names)) {
      cli::cli_text("Scheduler{?s}: {.val {scheduler_names}}")
    }
    if (length(submitted_ids)) {
      if (inherits(submitted_at, "POSIXt") && length(submitted_at)) {
        submitted_time <- format(
          submitted_at,
          format = "%Y-%m-%d %H:%M:%S %Z"
        )
        cli::cli_text("Submitted: {submitted_time}")
      } else {
        cli::cli_text("Submitted")
      }
      cli::cli_text(
        "Submitted job ID{?s}: {.code {unname(submitted_ids)}}"
      )
    }
    if (length(tracking_db)) {
      cli::cli_text("Tracking database: {.file {tracking_db}}")
    }
  })
}

#' Format a job summary object for printing
#' @noRd
.format_job_summary <- function(job_summary, ...) {
  theme <- .get_summary_theme()
  job_type <- switch(
    job_summary@input_type,
    oneliner = "One-liner",
    script = sprintf("%s Job", tools::toTitleCase(job_summary@language))
  )
  if (length(job_summary@input_value)) {
    input_value <- switch(
      job_summary@input_type,
      oneliner = sprintf("{.code %s}", job_summary@input_value),
      script = sprintf("{.file .../%s}", basename(job_summary@input_value))
    )
  } else {
    input_value <- .get_empty_label()
  }
  cli::cli_format_method({
    div <- cli::cli_div(theme = theme)
    cli::cli_text("{.pkg hpcR} {cli::symbol$line} {.strong {job_type}}")
    cli::cli_text("[", input_value, "]")
    ul_properties <- cli::cli_ul(c(
      .format_summary_row("scheduler", job_summary@scheduler_name),
      .format_summary_row(
        "job_directory", job_summary@job_directory, format = "path"
      )
    ))
    cli::cli_li("Resources:")
    ul_resources <- cli::cli_ul(c(
      .format_summary_row("n_nodes", job_summary@resources$n_nodes),
      .format_summary_row("n_cores", job_summary@resources$n_cores),
      .format_summary_row("wall_time", job_summary@resources$wall_time),
      .format_summary_row("total_memory", job_summary@resources$total_memory),
      .format_summary_row(
        "memory_per_core",
        job_summary@resources$memory_per_core
      )
    ))
    cli::cli_end(ul_resources)
    cli::cli_end(ul_properties)
    cli::cli_end(div)
  })
}

#' Internal function to format a summary row with label and value
#' @noRd
.format_summary_row <- function(name, value, format = NULL) {
  empty_label <- .get_empty_label()
  label <- .get_property_label(name)
  value <- if (is.null(value) || length(value) == 0) empty_label else value
  if (!is.null(format) && value != empty_label) {
    value <- sprintf("{.%s %s}", format, value)
  }
  paste0(label, ": ", value)
}

#' Internal function to get human-readable label for a property name
#' @noRd
.get_property_label <- function(property_names) {
  sapply(property_names, function(property_name) {
    switch(
      property_name,
      job_name = "Job name",
      scheduler = "Scheduler",
      job_directory = "Job Directory",
      resources = "Resources",
      n_nodes = "Number of Nodes",
      n_cores = "Number of Cores",
      wall_time = "Wall Time",
      total_memory = "Total Memory",
      memory_per_core = "Memory Per Core",
      packages = "Packages",
      property_name
    )
  })
}

#' Custom theming for job summary
#' @noRd
.get_summary_theme <- function () {
  list(
    "span.empty_value" = list(color = "grey90")
  )
}

#' Custom value for empty properties in summary
#' @noRd
.get_empty_label <- function() {
  structure("<none>", class = "empty_value")
}
