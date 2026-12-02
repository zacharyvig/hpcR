# Development-only parity check; run after devtools::load_all() with
# testthat::test_file("dev/test_tracking_braingnomes.R").
testthat::test_that("core SQLite tracking behavior matches BrainGnomes", {
  testthat::skip_if_not_installed("BrainGnomes")

  legacy_db <- tempfile(fileext = ".sqlite")
  current_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(c(legacy_db, current_db)), add = TRUE)

  BrainGnomes::insert_tracked_job(
    sqlite_db = legacy_db,
    job_id = "101",
    tracking_args = list(job_name = "parity-job", scheduler = "slurm")
  )
  BrainGnomes::update_tracked_job_status(
    sqlite_db = legacy_db,
    job_id = "101",
    status = "STARTED",
    strict = TRUE
  )
  legacy <- BrainGnomes::get_tracked_job_status(
    job_id = "101",
    sqlite_db = legacy_db
  )

  backend <- hpcR:::class_tracking_sqlite(db = current_db, timeout = 1)
  hpcR::tracking_init(backend)
  row_id <- hpcR::tracking_register(
    backend,
    data.frame(
      object_id = "parity-job",
      job_name = "parity-job",
      scheduler_name = "slurm",
      scheduler_job_id = "101"
    )
  )[[1]]
  hpcR::tracking_update(
    backend,
    row_id = row_id,
    status = "RUNNING",
    reported_by = "JOB",
    expected_status = "QUEUED"
  )
  current <- hpcR::tracking_query(backend, row_id = row_id)$rows

  testthat::expect_identical(legacy$status, "STARTED")
  testthat::expect_identical(current$status, "RUNNING")
  testthat::expect_identical(
    current$status,
    sub("^STARTED$", "RUNNING", toupper(legacy$status))
  )
  testthat::expect_identical(
    BrainGnomes:::pending_tracked_job_rows(legacy),
    current$object_id %in% hpcR::tracking_pending(backend)$object_id
  )
  testthat::expect_identical(
    hpcR::tracking_resolve_id(backend, "101", "slurm"),
    row_id
  )
})

testthat::test_that("dependency failure cascade matches BrainGnomes outcomes", {
  testthat::skip_if_not_installed("BrainGnomes")

  legacy_db <- tempfile(fileext = ".sqlite")
  current_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(c(legacy_db, current_db)), add = TRUE)
  job_ids <- c("201", "202", "203")
  object_ids <- c("root", "downstream", "grandchild")

  for (i in seq_along(job_ids)) {
    BrainGnomes::insert_tracked_job(
      sqlite_db = legacy_db,
      job_id = job_ids[[i]],
      tracking_args = list(
        job_name = object_ids[[i]],
        scheduler = "slurm"
      )
    )
  }
  BrainGnomes::add_tracked_job_parent(
    sqlite_db = legacy_db,
    job_id = job_ids[[2]],
    parent_job_id = job_ids[[1]]
  )
  BrainGnomes::add_tracked_job_parent(
    sqlite_db = legacy_db,
    job_id = job_ids[[3]],
    parent_job_id = job_ids[[2]]
  )
  BrainGnomes::update_tracked_job_status(
    sqlite_db = legacy_db,
    job_id = job_ids[[1]],
    status = "FAILED",
    cascade = TRUE,
    strict = TRUE
  )
  legacy_status <- vapply(job_ids, function(job_id) {
    BrainGnomes::get_tracked_job_status(
      job_id = job_id,
      sqlite_db = legacy_db
    )$status[[1]]
  }, character(1))

  backend <- hpcR:::class_tracking_sqlite(db = current_db, timeout = 1)
  hpcR::tracking_init(backend)
  row_ids <- hpcR::tracking_register(
    backend,
    data.frame(
      object_id = object_ids,
      job_name = object_ids,
      scheduler_name = "slurm",
      scheduler_job_id = job_ids
    ),
    edges = data.frame(
      upstream_object_id = c("root", "downstream"),
      downstream_object_id = c("downstream", "grandchild"),
      signal = "afterok"
    )
  )
  hpcR::tracking_update(
    backend,
    row_id = row_ids[["root"]],
    status = "FAILED",
    reported_by = "JOB",
    cascade = TRUE
  )
  current <- hpcR::tracking_query(backend)$rows
  current_status <- stats::setNames(current$status, current$object_id)
  expected <- sub("^FAILED_BY_EXT$", "SKIPPED", legacy_status)

  testthat::expect_identical(
    unname(current_status[object_ids]),
    unname(expected)
  )
})
