test_that("SQLite tracking generics initialize and register jobs, edges, and tags", {
  db <- tempfile(fileext = ".sqlite")
  backend <- class_tracking_sqlite(db = db, timeout = 1)

  tracking_init(backend)
  connection <- DBI::dbConnect(RSQLite::SQLite(), db)
  on.exit(DBI::dbDisconnect(connection), add = TRUE)
  expect_equal(
    DBI::dbGetQuery(connection, "PRAGMA user_version")[[1]],
    1L
  )

  jobs <- data.frame(
    object_id = c("upstream", "downstream"),
    sequence_id = "sequence-1",
    job_name = c("first", "second"),
    scheduler_name = "slurm",
    scheduler_job_id = c("101", "102"),
    stringsAsFactors = FALSE
  )
  edges <- data.frame(
    upstream_object_id = "upstream",
    downstream_object_id = "downstream",
    signal = "afterok"
  )
  row_ids <- tracking_register(
    backend,
    jobs,
    edges = edges,
    tags = list(upstream = list(subject = "01", run = 2L, complete = TRUE))
  )

  expect_identical(names(row_ids), c("upstream", "downstream"))
  expect_equal(unname(row_ids), c(1L, 2L))
  result <- tracking_query(backend, sequence_id = "sequence-1")
  expect_s3_class(result$rows, "tbl_df")
  expect_identical(result$rows$status, c("QUEUED", "QUEUED"))
  expect_identical(result$rows$reported_by, c("JOB", "JOB"))
  expect_equal(nrow(result$edges), 1L)
  expect_identical(result$edges$signal, "afterok")
  expect_setequal(
    paste(result$tags$key, result$tags$value, sep = "="),
    c("subject=01", "run=2", "complete=TRUE")
  )
})

test_that("tracking updates use compare-and-set and resolve scheduler IDs", {
  backend <- class_tracking_sqlite(
    db = tempfile(fileext = ".sqlite"),
    timeout = 1
  )
  tracking_init(backend)
  row_id <- tracking_register(
    backend,
    data.frame(
      object_id = "job-1",
      scheduler_name = "slurm",
      scheduler_job_id = "101"
    ),
    tags = list()
  )[[1]]

  expect_identical(
    tracking_resolve_id(backend, "101", scheduler_name = "slurm"),
    row_id
  )
  expect_true(is.na(tracking_resolve_id(backend, "missing")))
  expect_true(tracking_update(
    backend,
    row_id,
    status = "RUNNING",
    reported_by = "JOB",
    expected_status = "QUEUED"
  ))
  expect_false(tracking_update(
    backend,
    row_id,
    status = "FAILED",
    reported_by = "SCHEDULER",
    expected_status = "QUEUED"
  ))
  expect_identical(
    tracking_query(backend, object_id = "job-1")$rows$status,
    "RUNNING"
  )

  expect_error(
    tracking_resolve_id(backend, "101", retries = "invalid"),
    "retries",
    class = "rlang_error"
  )
  expect_error(
    tracking_resolve_id(backend, "101", wait = "invalid"),
    "wait",
    class = "rlang_error"
  )
  expect_error(
    tracking_query(backend, row_id = row_id, object_id = "job-1"),
    "only one",
    class = "rlang_error"
  )
})

test_that("tracking input errors use cli conditions", {
  backend <- class_tracking_sqlite(
    db = tempfile(fileext = ".sqlite"),
    timeout = 1
  )

  expect_error(
    tracking_register(backend, list()),
    "data frame",
    class = "rlang_error"
  )
  expect_error(
    tracking_register(
      backend,
      data.frame(
        object_id = "job-1",
        scheduler_name = "slurm",
        scheduler_job_id = "101"
      ),
      tags = "invalid"
    ),
    "named list",
    class = "rlang_error"
  )
  expect_error(
    tracking_register(backend, data.frame(object_id = "job-1")),
    "missing required columns",
    class = "rlang_error"
  )
})

test_that("tracking_pending includes inferred rows and excludes terminal rows", {
  backend <- class_tracking_sqlite(
    db = tempfile(fileext = ".sqlite"),
    timeout = 1
  )
  tracking_init(backend)
  row_ids <- tracking_register(
    backend,
    data.frame(
      object_id = c("queued", "completed", "inferred"),
      scheduler_name = "local",
      scheduler_job_id = c("1", "2", "3")
    )
  )
  tracking_update(
    backend, row_ids[["completed"]], "COMPLETED", "JOB"
  )
  tracking_update(
    backend, row_ids[["inferred"]], "SKIPPED", "INFERRED"
  )

  pending <- tracking_pending(backend)
  expect_setequal(pending$object_id, c("queued", "inferred"))
})

test_that("tracking cascade follows dependency signals recursively", {
  backend <- class_tracking_sqlite(
    db = tempfile(fileext = ".sqlite"),
    timeout = 1
  )
  tracking_init(backend)
  object_ids <- c(
    "failed", "failed-downstream", "transitive-downstream",
    "afterany-downstream", "running-downstream", "completed-downstream",
    "aftercorr-downstream", "completed", "afternotok-downstream",
    "afterok-downstream"
  )
  jobs <- data.frame(
    object_id = object_ids,
    job_name = object_ids,
    scheduler_name = "slurm",
    scheduler_job_id = as.character(seq_along(object_ids))
  )
  edges <- data.frame(
    upstream_object_id = c(
      "failed", "failed-downstream", "failed", "failed", "failed", "failed",
      "completed", "completed"
    ),
    downstream_object_id = c(
      "failed-downstream", "transitive-downstream", "afterany-downstream",
      "running-downstream", "completed-downstream", "aftercorr-downstream",
      "afternotok-downstream", "afterok-downstream"
    ),
    signal = c(
      "afterok", "afterok", "afterany", "afterok", "afterok", "aftercorr",
      "afternotok", "afterok"
    )
  )
  row_ids <- tracking_register(backend, jobs, edges = edges)
  tracking_update(
    backend, row_ids[["running-downstream"]], "RUNNING", "JOB"
  )
  tracking_update(
    backend, row_ids[["completed-downstream"]], "COMPLETED", "JOB"
  )

  expect_true(tracking_update(
    backend, row_ids[["failed"]], "FAILED", "JOB", cascade = TRUE
  ))
  expect_true(tracking_update(
    backend, row_ids[["completed"]], "COMPLETED", "JOB"
  ))
  expect_equal(tracking_cascade(backend, row_ids[["completed"]]), 1L)
  expect_equal(tracking_cascade(backend, row_ids[["failed"]]), 0L)

  rows <- tracking_query(backend)$rows
  status <- stats::setNames(rows$status, rows$object_id)
  expect_identical(
    unname(status[c("failed-downstream", "transitive-downstream",
                    "aftercorr-downstream", "afternotok-downstream")]),
    rep("SKIPPED", 4)
  )
  expect_identical(status[["afterany-downstream"]], "QUEUED")
  expect_identical(status[["running-downstream"]], "RUNNING")
  expect_identical(status[["completed-downstream"]], "COMPLETED")
  expect_identical(status[["afterok-downstream"]], "QUEUED")
  expect_identical(
    tracking_query(backend, object_id = "failed-downstream")$rows$reported_by,
    "INFERRED"
  )
  expect_match(
    tracking_query(backend, object_id = "failed-downstream")$rows$note,
    "failed"
  )
})

test_that("tracking writers refuse a database from a newer schema version", {
  backend <- class_tracking_sqlite(
    db = tempfile(fileext = ".sqlite"),
    timeout = 1
  )
  connection <- DBI::dbConnect(RSQLite::SQLite(), backend@db)
  DBI::dbExecute(connection, "PRAGMA user_version = 2")
  DBI::dbDisconnect(connection)

  expect_error(
    tracking_init(backend),
    "newer than supported",
    class = "rlang_error"
  )
})

test_that("tracking schema invariant errors are classified as internal", {
  db <- tempfile(fileext = ".sqlite")
  connection <- DBI::dbConnect(RSQLite::SQLite(), db)
  DBI::dbExecute(connection, "CREATE TABLE job_tracking (row_id INTEGER)")
  DBI::dbDisconnect(connection)

  error <- tryCatch(
    tracking_init(class_tracking_sqlite(db = db, timeout = 1)),
    error = identity
  )

  expect_match(paste(error$footer, collapse = " "), "internal error")
})

test_that("reconciliation reports its deferred implementation", {
  backend <- class_tracking_sqlite(
    db = tempfile(fileext = ".sqlite"),
    timeout = 1
  )

  expect_error(tracking_reconcile(backend), "not implemented yet")
})
