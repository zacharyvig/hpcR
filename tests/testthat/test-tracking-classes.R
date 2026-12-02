test_that("tracking configuration classes use S7 property types", {
  tracking <- class_pb_tracking()

  expect_true(S7::S7_inherits(tracking, class_pb_tracking))
  expect_false(tracking@enabled)
  expect_null(tracking@db)
  expect_identical(tracking@backend, "sqlite")
  expect_null(tracking@timeout)
  expect_true(tracking@cascade)
  expect_identical(tracking@tags, list())

  expect_error(class_pb_tracking(enabled = "yes"), "logical")
  expect_error(class_pb_tracking(backend = 1), "character")
  expect_error(class_pb_tracking(cascade = "yes"), "logical")
  expect_error(class_pb_tracking(tags = "value"), "list")
})

test_that("jobs have a disabled tracking property block by default", {
  job <- rjob("tracked")
  expect_true(S7::S7_inherits(job@.tracking, class_pb_tracking))
  expect_false(job@.tracking@enabled)

  unlocked_job <- class_job()
  expect_error(
    unlocked_job + class_job_update(updates = list(.tracking = "invalid")),
    "must be configured"
  )
  expect_error(job@.tracking <- class_pb_tracking(), "is locked")

  job <- job + track(db = "tracking.sqlite")
  expect_true(job@.tracking@enabled)
  expect_identical(job@.tracking@db, "tracking.sqlite")
})

test_that("submission metadata uses a guarded property block", {
  job <- class_job()
  sequence <- class_job_sequence()

  expect_true(S7::S7_inherits(job@.submission, class_pb_submission))
  expect_true(S7::S7_inherits(sequence@.submission, class_pb_submission))
  expect_identical(job@.submission@job_id, character(0))
  expect_null(job@.submission@db)
  expect_error(class_pb_submission(job_id = 123), "character")

  job@.submission <- class_pb_submission(job_id = "123")
  expect_identical(job@.submission@job_id, "123")

  locked_job <- rjob("locked")
  expect_error(
    locked_job@.submission <- class_pb_submission(),
    "is locked"
  )
})

test_that("SQLite tracking backend uses S7 property types", {
  backend <- class_tracking_sqlite(db = "tracking.sqlite", timeout = 10)

  expect_true(S7::S7_inherits(backend, class_tracking_backend))
  expect_identical(backend@db, "tracking.sqlite")
  expect_equal(backend@timeout, 10)

  expect_error(class_tracking_sqlite(db = 1, timeout = 10), "character")
  expect_error(
    class_tracking_sqlite(db = "tracking.sqlite", timeout = "10"),
    "integer.*double"
  )
})

test_that("job status wraps a data frame with typed metadata", {
  data <- tibble::tibble(job_id = "123")
  status <- class_job_status(data = data, source = "scheduler")

  expect_true(S7::S7_inherits(status, class_job_status))
  expect_equal(status@data, data)
  expect_identical(status@source, "scheduler")
  expect_identical(status@db, character(0))
  expect_s3_class(status@queried_at, "POSIXct")

  expect_error(class_job_status(data = data, source = 1), "character")
  expect_error(
    class_job_status(data = data, source = "scheduler", db = 1),
    "character"
  )
})

test_that("job sequence metadata uses sequence IDs", {
  job_metadata <- rjob("job")@.metadata
  sequence_metadata <- class_job_sequence()@.metadata

  expect_match(job_metadata@object_id, "^hpcR_j_")
  expect_match(sequence_metadata@object_id, "^hpcR_s_")
  expect_s3_class(job_metadata@created_at, "POSIXct")
  expect_s3_class(sequence_metadata@created_at, "POSIXct")
  expect_s3_class(class_pb_submission()@submitted_at, "POSIXct")
  expect_length(class_pb_submission()@submitted_at, 0)
})
