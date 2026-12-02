test_that("tracking databases resolve to one sequence path", {
  other_directory <- tempfile("tracking-sequence-")
  dir.create(other_directory)
  withr::defer(unlink(other_directory, recursive = TRUE))

  expect_null(.resolve_tracking_db(rjob("untracked")))
  expect_null(.resolve_tracking_db(rjob("first") %->% rjob("second")))

  first <- rjob("first") +
    job_directory(tempdir()) +
    track()
  second <- rjob("second") +
    job_directory(other_directory) +
    track()
  sequence <- first %->% second

  expected <- normalizePath(
    file.path(tempdir(), ".hpcR", "hpcR_first.sqlite"),
    winslash = "/",
    mustWork = FALSE
  )
  expect_identical(.resolve_tracking_db(sequence), expected)
  expect_identical(
    .resolve_tracking_db(rjob("standalone") + track()),
    normalizePath(
      file.path(getwd(), ".hpcR", "hpcR_standalone.sqlite"),
      winslash = "/",
      mustWork = FALSE
    )
  )

  tracked <- (rjob("first") + job_directory(tempdir()) + track()) %->%
    (rjob("second") + job_directory(other_directory) + track())
  tracked <- tracked + track()
  resolved_jobs <- tracked@sequence_graph@node_objects
  expect_true(all(vapply(resolved_jobs, function(job) {
    identical(job@.tracking@db, expected)
  }, logical(1))))
})

test_that("sequences reject conflicting explicit tracking databases", {
  first <- rjob("first") + track(db = file.path(tempdir(), "first.sqlite"))
  second <- rjob("second") + track(db = file.path(tempdir(), "second.sqlite"))
  sequence <- first %->% second

  expect_error(
    .resolve_tracking_db(sequence),
    "different explicit databases.*first.*second",
    class = "rlang_error"
  )
})

test_that("adding tracking to a sequence updates every job", {
  first <- rjob("first")
  second <- rjob("second")
  sequence <- first %->% second
  db <- file.path(tempdir(), "shared.sqlite")

  expect_no_warning(
    tracked <- sequence + track(db = db, tags = list(run = 2L))
  )
  jobs <- tracked@sequence_graph@node_objects
  expected_db <- normalizePath(db, winslash = "/", mustWork = FALSE)

  expect_true(all(vapply(jobs, function(job) {
    S7::S7_inherits(job@.tracking, class_pb_tracking)
  }, logical(1))))
  expect_true(all(vapply(jobs, function(job) {
    identical(job@.tracking@db, expected_db)
  }, logical(1))))
  expect_true(all(vapply(jobs, function(job) {
    identical(job@.tracking@tags, list(run = 2L))
  }, logical(1))))
})

test_that("sequence overwrite warnings identify affected jobs", {
  first <- rjob("first") + track(tags = list(old = "value"))
  second <- rjob("second")
  sequence <- first %->% second

  expect_warning(
    sequence + track(tags = list(new = "value")),
    "first"
  )
})

test_that("sequence registration edges carry downstream wait signals", {
  first <- rjob("first") + track()
  second <- rjob("second") +
    track() +
    sequencing(upstream_ids = "external", wait_signal = "afterany")
  sequence <- first %->% second

  edges <- .tracking_sequence_edges(sequence)

  expect_identical(edges$upstream_object_id, first@.metadata@object_id)
  expect_identical(edges$downstream_object_id, second@.metadata@object_id)
  expect_identical(edges$signal, "afterany")

  backend <- class_tracking_sqlite(
    db = tempfile(fileext = ".sqlite"),
    timeout = 1
  )
  tracking_init(backend)
  tracking_register(
    backend,
    data.frame(
      object_id = c(first@.metadata@object_id, second@.metadata@object_id),
      sequence_id = "sequence",
      scheduler_name = "local",
      scheduler_job_id = c("1", "2")
    ),
    edges = edges
  )
  expect_identical(
    tracking_query(backend, sequence_id = "sequence")$edges$signal,
    "afterany"
  )
})

test_that("sequencing validates and forwards supported wait signals", {
  job <- rjob("dependent") +
    scheduler("slurm") +
    sequencing(upstream_ids = "123", wait_signal = "afterany")

  expect_identical(.get_submit_control(job)$wait_signal, "afterany")
  expect_error(
    rjob("invalid") +
      sequencing(upstream_ids = "123", wait_signal = "unsupported"),
    "wait_signal",
    class = "rlang_error"
  )
})
