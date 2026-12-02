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
