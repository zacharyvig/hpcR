test_that("Slurm array parents wait for active tasks and retain failures", {
  records <- data.frame(
    JobID = c("40", "40_0", "40_1", "40_1.batch", "401_0", "41"),
    State = c("PENDING", "COMPLETED", "RUNNING+", "FAILED", "FAILED", "CANCELLED by 123"),
    Start = c("Unknown", "12:03", "12:01", "12:05", "12:05", "12:06"),
    End = "12:10"
  )
  ids <- c("41", "40", "40_0", "99", "40")
  result <- .aggregate_slurm(records, ids)
  expect_identical(result$JobID, ids)
  expect_identical(unname(.standardize_statuses(result, "slurm")),
                   c("CANCELLED", "RUNNING", "COMPLETED", "MISSING", "RUNNING"))
  expect_identical(result$Start[2], "12:01")
  expect_true(is.na(result$End[2]))
  expect_match(result$QueryDetail[2], "COMPLETED=1, RUNNING=1")
  records$State[2] <- "OUT_OF_MEMORY"
  observed <- c("PENDING", "SUSPENDED", "new", "COMPLETED", NA)
  expected <- c("QUEUED", "SUSPENDED", "UNKNOWN", "FAILED", "MISSING")
  for (i in seq_along(observed)) {
    records$State[3] <- observed[i]
    expect_identical(.aggregate_slurm(records, "40")$State, expected[i])
  }
})

test_that("sacct requests are bounded and preserve exact IDs and order", {
  calls <- 0L
  local_mocked_bindings(.scheduler_query = function(command, args, timeout, env) {
    calls <<- calls + 1L
    expect_identical(command, "sacct")
    expect_true(all(c("--array", "-X", "-P") %in% args))
    expect_equal(timeout, 3)
    if (calls == 1L) {
      c("JobID|State", "12345678901234567890_1|COMPLETING", "2|CONFIGURING")
    } else {
      structure("unavailable", status = 1L)
    }
  })
  ids <- c("12345678901234567890", as.character(2:201))
  expect_warning(out <- check_job_status(ids, scheduler_name = "slurm",
                                        control = list(query_timeout = 3)), "unavailable")
  expect_identical(names(out), ids)
  expect_identical(unname(out[c(1, 2, 3, 201)]),
                   c("RUNNING", "QUEUED", "MISSING", "UNAVAILABLE"))
  expect_identical(calls, 2L)
})

test_that("empty and malformed Slurm responses have different meanings", {
  response <- character()
  local_mocked_bindings(.scheduler_query = function(...) response)
  for (reply in list(character(), "JobID|State")) {
    response <- reply
    expect_identical(check_job_status("2"), c("2" = "MISSING"))
  }
  response <- "garbage"
  expect_warning(out <- check_job_status("2"), "unavailable")
  expect_identical(out, c("2" = "UNAVAILABLE"))
  response <- c("JobID|State", "1_1|FAILED", "1_2|PENDING", "2|COMPLETED")
  expect_identical(check_job_status(user = "alice"), c("1" = "QUEUED", "2" = "COMPLETED"))
})

test_that("a wait only polls unresolved IDs after terminal evidence", {
  seen <- list()
  local_mocked_bindings(.check_job_status = function(job_ids, ...) {
    seen[[length(seen) + 1L]] <<- job_ids
    if (length(seen) == 1L) c("2" = "RUNNING", "1" = "FAILED") else c("2" = "COMPLETED")
  })
  expect_false(wait_for_job(c("1", "2"), 0.1, 3, "slurm"))
  expect_identical(seen, list(c("1", "2"), "2"))
})

test_that("active PBS jobs outrank stale exit evidence and outages stay uncertain", {
  local_mocked_bindings(
    .torque_qstat_full = function(job_id) switch(job_id,
      running = c("job_state = R", "Exit_status = 1", "comment = Job deleted by user"),
      finished = c("job_state = F", "Exit_status = 0"),
      unknown = "job_state = C",
      offline = structure("connection refused", status = 1L)
    ),
    .torque_tracejob = function(...) stop("stale history")
  )
  ids <- c("running", "finished", "unknown", "offline")
  expect_identical(unname(check_job_status(ids, scheduler_name = "torque")),
                   c("RUNNING", "COMPLETED", "UNKNOWN", "UNAVAILABLE"))
})

test_that("asynchronous submission rejects conflicting flags before dispatch", {
  local_mocked_bindings(.invoke_system_hpc = function(...) stop("dispatched"))
  for (option in c("--quiet", "-W", "--test-only", "-dafterok:1", "--export=ALL")) {
    expect_error(submit_job("job.sh", control = list(scheduler_arguments = option)), "conflict")
  }
  for (option in c("-z", "-I", "-W block=true", "-Wdepend=afterok:2", "-v X")) {
    expect_error(submit_job("job.sh", scheduler_name = "qsub",
                            control = list(scheduler_arguments = option)), "conflict")
  }
  expect_error(.scheduler_tokens("--comment='unfinished"), "Unclosed")
  expect_error(submit_job("job.sh", env_variables = "unnamed"), "unique")
})

test_that("Slurm submissions preserve argv, environment values and dependency policy", {
  skip_on_os("windows")
  bin <- withr::local_tempdir()
  withr::local_path(bin)
  log <- file.path(bin, "args")
  withr::local_envvar(c(HPCR_TEST_LOG = log, HPCR_TEST_VALUE = "unchanged"))
  script <- file.path(bin, "sbatch")
  writeLines(c("#!/bin/sh", 'printf "%s\\n" "$@" "$HPCR_TEST_VALUE" > "$HPCR_TEST_LOG"',
               "echo 'site notice'", "echo '123;cluster'"), script)
  Sys.chmod(script)
  value <- "a,b $HOME 'example'"
  path <- file.path(bin, "script with spaces.sh")
  echo <- capture.output(id <- submit_job(
    path, upstream = c("40", "42"), env_variables = c(HPCR_TEST_VALUE = value),
    echo = TRUE, control = list(scheduler_arguments = c("-n 2", "--comment='two words'"))
  ))
  expect_identical(id, "123")
  expect_identical(readLines(log), c("-n", "2", "--comment=two words",
    "--export=HPCR_TEST_VALUE", "--dependency=afterok:40:42",
    "--kill-on-invalid-dep=yes", path, value))
  expect_identical(Sys.getenv("HPCR_TEST_VALUE"), "unchanged")
  expect_false(any(grepl("example", echo)))

  job <- rjob("job name") + code({ print(1) }) + job_directory(bin) +
    scheduler("slurm", c("--kill-on-invalid-dep=no", "--array=1-10%2")) +
    sequencing(upstream_ids = "44") + resources(n_nodes = 2, n_cores = 4)
  expect_identical(job_id(suppressMessages(submit(job))), "123")
  args <- readLines(log)
  expect_true(all(c("--job-name=job name", "--array=1-10%2", "-n", "4") %in% args))
  expect_identical(grep("kill-on-invalid", args, value = TRUE), "--kill-on-invalid-dep=no")

  writeLines(c("#!/bin/sh", "echo 'Submitted batch job 42'", "echo 43"), script)
  expect_warning(result <- submit_job(path), "before retrying")
  expect_null(result)
  expect_error(submit_job(path, fail_on_error = TRUE), "No unique job ID")
})

test_that("qsub oneliners use literal stdin and preserve array IDs", {
  skip_on_os("windows")
  bin <- withr::local_tempdir()
  withr::local_path(bin)
  withr::local_envvar(c(HPCR_TEST_LOG = file.path(bin, "log")))
  script <- file.path(bin, "qsub")
  writeLines(c("#!/bin/sh", 'printf "%s\\n" "$@" > "$HPCR_TEST_LOG"',
               'cat >> "$HPCR_TEST_LOG"', "echo '456[].server'"), script)
  Sys.chmod(script)
  input <- "echo '$HOME'"
  id <- submit_job(input, "oneliner", "torque", upstream = "123.server",
                   control = list(scheduler_arguments = "-l walltime=1:00:00"))
  expect_identical(id, "456[].server")
  expect_identical(readLines(Sys.getenv("HPCR_TEST_LOG")),
                   c("-l", "walltime=1:00:00", "-W", "depend=afterok:123.server", input))
})

test_that("local jobs retain individual exit results and gate dependents", {
  skip_on_os("windows")
  dir <- withr::local_tempdir()
  failed <- submit_job("exit 9", "oneliner", "local")
  ok <- submit_job("exit 0", "oneliner", "local")
  expect_false(wait_for_job(c(ok, failed), 0.1, 5, "local"))
  expect_identical(unname(check_job_status(c(ok, failed), scheduler_name = "local")),
                   c("COMPLETED", "FAILED"))
  expect_error(submit_job("exit 0", "oneliner", "local", TRUE, upstream = failed),
               "Upstream job failed")
  job <- rjob("inline") + code({ writeLines("done", "output.txt") }) +
    job_directory(dir) + scheduler("local")
  first <- compile(job)@input@input_value
  second <- compile(job)@input@input_value
  expect_false(identical(first, second))
  expect_true(wait_for_job(job_id(suppressMessages(submit(job))), 0.1, 10, "local"))
  expect_identical(readLines(file.path(dir, "output.txt")), "done")
})

test_that("sequence preflight detects incompatible edges before any launch", {
  local_mocked_bindings(.submit_job = function(...) stop("launched"))
  a <- oneliner("true")
  b <- rjob("cluster") + code({ print(1) }) + scheduler("slurm")
  expect_error(submit(a %->% b), "same scheduler")
})

test_that("Slurm options resolve aliases and isolate incompatible environment defaults", {
  args <- .scheduler_options(c(
    "-n 4", "--mem=4G", "-pgeneral", "--gres=gpu:1", "--mem-per-cpu=2G",
    "--ntasks=8", "--partition", "batch", "--gres=scratch:1"
  ), TRUE)
  expect_identical(args, c("--gres=gpu:1", "--mem-per-cpu=2G", "--ntasks=8",
                           "--partition", "batch", "--gres=scratch:1"))
  withr::local_envvar(c(SBATCH_WAIT = "1", SBATCH_MEM_PER_NODE = "1G", SBATCH_QOS = "test"))
  env <- .child_env(NULL, "sbatch", args)
  expect_false(any(c("SBATCH_WAIT", "SBATCH_MEM_PER_NODE") %in% names(env)))
  expect_identical(env[["SBATCH_QOS"]], "test")
  expect_identical(Sys.getenv("SBATCH_WAIT"), "1")
  expect_error(.scheduler_options("--partition --mem=4G", TRUE), "Missing value")
})

test_that("an unconfirmed sequence submission stops before downstream dispatch", {
  count <- 0L
  local_mocked_bindings(.submit_job = function(...) {
    count <<- count + 1L
    NULL
  })
  a <- oneliner("true", "a")
  b <- oneliner("true", "b")
  expect_error(suppressMessages(submit(a %->% b)), "no scheduler ID")
  expect_identical(count, 1L)
})
