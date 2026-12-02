#' Utility functions for hpcR
#' @name hpcR_utils
NULL

#' @param scheduler_name Scheduler name to standardize
#' @param strict Logical. If \code{TRUE}, throws an error if the scheduler name
#' is not recognized. Otherwise, returns the input scheduler name.
#' @rdname hpcR_utils
#' @export
standardize_scheduler_name <- function(scheduler_name, strict = FALSE) {
  scheduler_name <- tolower(scheduler_name)
  scheduler_name <- switch(scheduler_name,
    "sbatch" = "slurm",
    "qsub" = "torque",
    "sh" = "local",
    scheduler_name
  )
  supported_schedulers <- get_supported_schedulers(include_alias = FALSE)
  if (strict && !scheduler_name %in% supported_schedulers) {
    cli::cli_abort("Invalid scheduler: {scheduler_name}")
  }
  scheduler_name
}

#' @param hpc_only Logical. If \code{TRUE}, only returns HPC schedulers,
#' excluding local scheduler and aliases. Default: \code{FALSE}.
#' @param include_alias Logical. If \code{TRUE}, includes aliases for HPC and
#' local schedulers. Default: \code{FALSE}.
#' @rdname hpcR_utils
#' @export
get_supported_schedulers <- function(hpc_only = FALSE, include_alias = TRUE) {
  # central definition of hpc schedulers and aliases
  hpc <- c("slurm", "torque")
  hpc_alias <- c("sbatch", "qsub")
  local_alias <- c("sh")
  c(
    hpc,
    if (include_alias) hpc_alias,
    if (include_alias && !hpc_only) local_alias,
    if (!hpc_only) "local"
  )
}

#' @rdname hpcR_utils
#' @export
get_supported_languages <- function() {
  c("R")
}
