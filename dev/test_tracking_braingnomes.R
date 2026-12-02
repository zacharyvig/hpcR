# Development-only parity check; run after devtools::load_all() with
# testthat::test_file("dev/test_tracking_braingnomes.R").
# Use separate files: both packages create `job_tracking`, but with
# incompatible schemas (`job_id` in BrainGnomes vs `scheduler_job_id` in hpcR).
.tracking_test_fields <- function(db) {
  connection <- DBI::dbConnect(RSQLite::SQLite(), db)
  on.exit(DBI::dbDisconnect(connection), add = TRUE)
  DBI::dbGetQuery(connection, "PRAGMA table_info(job_tracking)")$name
}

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

testthat::test_that("pending classification and status mapping match by state", {
  testthat::skip_if_not_installed("BrainGnomes")

  legacy_db <- tempfile(fileext = ".sqlite")
  current_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(c(legacy_db, current_db)), add = TRUE)
  object_ids <- c(
    "queued", "started", "completed", "failed", "cancelled",
    "external-pending", "external-confirmed"
  )
  legacy_status <- c(
    "QUEUED", "STARTED", "COMPLETED", "FAILED", "CANCELLED",
    "FAILED_BY_EXT", "FAILED_BY_EXT"
  )
  terminal_evidence <- c(NA, NA, NA, NA, NA, NA, "FAILED")

  for (i in seq_along(object_ids)) {
    BrainGnomes::insert_tracked_job(
      sqlite_db = legacy_db,
      job_id = as.character(i),
      tracking_args = list(
        job_name = object_ids[[i]],
        scheduler = "slurm",
        status = legacy_status[[i]],
        scheduler_terminal_state = terminal_evidence[[i]]
      )
    )
  }
  legacy_rows <- do.call(rbind, lapply(seq_along(object_ids), function(i) {
    BrainGnomes::get_tracked_job_status(
      job_id = as.character(i),
      sqlite_db = legacy_db
    )
  }))
  legacy_pending <- BrainGnomes:::pending_tracked_job_rows(legacy_rows)

  backend <- hpcR:::class_tracking_sqlite(db = current_db, timeout = 1)
  hpcR::tracking_init(backend)
  row_ids <- hpcR::tracking_register(
    backend,
    data.frame(
      object_id = object_ids,
      scheduler_name = "slurm",
      scheduler_job_id = as.character(seq_along(object_ids))
    )
  )
  current_status <- c(
    "QUEUED", "RUNNING", "COMPLETED", "FAILED", "CANCELLED",
    "SKIPPED", "SKIPPED"
  )
  reporter <- c("JOB", "JOB", "JOB", "JOB", "JOB", "INFERRED", "SCHEDULER")
  for (i in seq_along(object_ids)) {
    if (current_status[[i]] != "QUEUED") {
      hpcR::tracking_update(
        backend,
        row_id = row_ids[[i]],
        status = current_status[[i]],
        reported_by = reporter[[i]],
        expected_status = "QUEUED"
      )
    }
  }
  current <- hpcR::tracking_query(backend)$rows
  mapped_legacy <- legacy_status
  mapped_legacy[mapped_legacy == "STARTED"] <- "RUNNING"
  mapped_legacy[mapped_legacy == "FAILED_BY_EXT"] <- "SKIPPED"
  current_pending <- object_ids %in% hpcR::tracking_pending(backend)$object_id

  testthat::expect_identical(
    unname(stats::setNames(current$status, current$object_id)[object_ids]),
    mapped_legacy
  )
  testthat::expect_identical(legacy_pending, current_pending)
  testthat::expect_identical(
    unname(stats::setNames(current$reported_by, current$object_id)[
      "external-pending"
    ]),
    "INFERRED"
  )
})

testthat::test_that("scheduler ID resolver helpers agree on exact matches", {
  testthat::skip_if_not_installed("BrainGnomes")

  legacy_db <- tempfile(fileext = ".sqlite")
  current_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(c(legacy_db, current_db)), add = TRUE)
  BrainGnomes::insert_tracked_job(
    sqlite_db = legacy_db,
    job_id = "array[7]",
    tracking_args = list(scheduler = "slurm")
  )
  legacy_resolve <- BrainGnomes:::resolve_tracked_job_id
  legacy_match <- legacy_resolve(legacy_db, "array[7]")
  legacy_missing <- legacy_resolve(legacy_db, "not-present")

  backend <- hpcR:::class_tracking_sqlite(db = current_db, timeout = 1)
  hpcR::tracking_init(backend)
  row_id <- hpcR::tracking_register(
    backend,
    data.frame(
      object_id = "array-job",
      scheduler_name = "slurm",
      scheduler_job_id = "array[7]"
    )
  )[[1]]

  testthat::expect_identical(legacy_match, "array[7]")
  testthat::expect_null(legacy_missing)
  testthat::expect_identical(
    hpcR::tracking_resolve_id(backend, "array[7]", "slurm"),
    row_id
  )
  testthat::expect_true(is.na(
    hpcR::tracking_resolve_id(backend, "not-present", "slurm")
  ))
})

testthat::test_that("schema setup helpers are repeatable", {
  testthat::skip_if_not_installed("BrainGnomes")

  legacy_db <- tempfile(fileext = ".sqlite")
  current_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(c(legacy_db, current_db)), add = TRUE)
  BrainGnomes::insert_tracked_job(
    sqlite_db = legacy_db,
    job_id = "301",
    tracking_args = list(scheduler = "slurm")
  )
  ensure_legacy_schema <- BrainGnomes:::ensure_tracking_db_schema
  ensure_legacy_schema(legacy_db)
  legacy_fields <- .tracking_test_fields(legacy_db)
  ensure_legacy_schema(legacy_db)
  legacy_fields_again <- .tracking_test_fields(legacy_db)

  backend <- hpcR:::class_tracking_sqlite(db = current_db, timeout = 1)
  hpcR::tracking_init(backend)
  current_fields <- .tracking_test_fields(current_db)
  hpcR::tracking_init(backend)
  current_fields_again <- .tracking_test_fields(current_db)

  testthat::expect_identical(legacy_fields_again, legacy_fields)
  testthat::expect_identical(current_fields_again, current_fields)
  testthat::expect_true("job_id" %in% legacy_fields)
  testthat::expect_true("scheduler_job_id" %in% current_fields)
})

testthat::test_that("dependency failure cascade matches BrainGnomes outcomes", {
  testthat::skip_if_not_installed("BrainGnomes")

  legacy_db <- tempfile(fileext = ".sqlite")
  current_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(c(legacy_db, current_db)), add = TRUE)
  job_ids <- c("201", "202", "203")
  object_ids <- c("root", "downstream", "transitive-downstream")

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
      downstream_object_id = c("downstream", "transitive-downstream"),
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

testthat::test_that("cascade helpers independently mark recursive descendants", {
  testthat::skip_if_not_installed("BrainGnomes")

  legacy_db <- tempfile(fileext = ".sqlite")
  current_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(c(legacy_db, current_db)), add = TRUE)
  job_ids <- c("401", "402", "403")
  object_ids <- c("root", "downstream", "transitive-downstream")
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
    strict = TRUE
  )
  BrainGnomes:::cascade_tracked_job_failure(legacy_db, job_ids[[1]])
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
      downstream_object_id = c("downstream", "transitive-downstream"),
      signal = "afterok"
    )
  )
  hpcR::tracking_update(
    backend,
    row_id = row_ids[["root"]],
    status = "FAILED",
    reported_by = "JOB"
  )
  hpcR::tracking_cascade(backend, row_ids[["root"]])
  current <- hpcR::tracking_query(backend)$rows
  current_status <- stats::setNames(current$status, current$object_id)
  expected <- sub("^FAILED_BY_EXT$", "SKIPPED", legacy_status)

  testthat::expect_identical(
    unname(current_status[object_ids]),
    unname(expected)
  )
})
