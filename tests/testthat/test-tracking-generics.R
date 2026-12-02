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
    tags = list(upstream = list(subject = "01"))
  )

  expect_identical(names(row_ids), c("upstream", "downstream"))
  expect_equal(unname(row_ids), c(1L, 2L))
  result <- tracking_query(backend, sequence_id = "sequence-1")
  expect_s3_class(result$rows, "tbl_df")
  expect_identical(result$rows$status, c("QUEUED", "QUEUED"))
  expect_identical(result$rows$reported_by, c("JOB", "JOB"))
  expect_equal(nrow(result$edges), 1L)
  expect_identical(result$edges$signal, "afterok")
  expect_identical(result$tags$key, "subject")
  expect_identical(result$tags$value, "01")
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

test_that("tracking writers refuse a database from a newer schema version", {
  backend <- class_tracking_sqlite(
    db = tempfile(fileext = ".sqlite"),
    timeout = 1
  )
  connection <- DBI::dbConnect(RSQLite::SQLite(), backend@db)
  DBI::dbExecute(connection, "PRAGMA user_version = 2")
  DBI::dbDisconnect(connection)

  expect_error(tracking_init(backend), "newer than supported")
})

test_that("cascade and reconciliation generics report deferred implementations", {
  backend <- class_tracking_sqlite(
    db = tempfile(fileext = ".sqlite"),
    timeout = 1
  )

  expect_error(tracking_cascade(backend, 1L), "not implemented yet")
  expect_error(tracking_reconcile(backend), "not implemented yet")
})
