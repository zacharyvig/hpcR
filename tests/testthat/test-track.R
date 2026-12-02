test_that("track creates a tracking update with documented defaults", {
  update <- track()

  expect_true(is_job_update(update))
  tracking <- update@updates[[".tracking"]]
  expect_true(S7::S7_inherits(tracking, class_pb_tracking))
  expect_true(tracking@enabled)
  expect_null(tracking@db)
  expect_null(tracking@timeout)
  expect_true(tracking@cascade)
  expect_identical(tracking@tags, list())

  expect_no_warning(job <- rjob("tracked") + update)
  expect_true(S7::S7_inherits(job@.tracking, class_pb_tracking))
  expect_true(job@.tracking@enabled)
})

test_that("track stores valid user-supplied settings", {
  job <- rjob("tracked") + track(
    db = file.path(tempdir(), "tracking.sqlite"),
    timeout = 2.5,
    cascade = FALSE,
    tags = list(subject = "01", run = 2L)
  )

  expect_identical(job@.tracking@db, file.path(tempdir(), "tracking.sqlite"))
  expect_identical(job@.tracking@timeout, 2.5)
  expect_false(job@.tracking@cascade)
  expect_identical(job@.tracking@tags, list(subject = "01", run = 2L))
})

test_that("track validates its public settings when applied to a job", {
  job <- rjob("tracked")

  expect_error(job + track(db = ""), "db", class = "rlang_error")
  expect_error(job + track(db = 1), "db")
  expect_error(job + track(db = NA_character_), "db")
  expect_error(job + track(db = tempdir()), "directory")
  expect_error(job + track(timeout = -1), "timeout")
  expect_error(job + track(timeout = "30"), "timeout")
  expect_error(job + track(timeout = Inf), "timeout")
  expect_error(job + track(timeout = c(1, 2)), "timeout")
  expect_error(job + track(timeout = NA_real_), "timeout")
  expect_error(job + track(cascade = NA), "cascade")
  expect_error(job + track(cascade = c(TRUE, FALSE)), "cascade")
})

test_that("track requires valid tag names and scalar atomic values", {
  job <- rjob("tracked")

  expect_error(job + track(tags = list("unnamed")), "names")

  duplicate_names <- structure(
    list("one", "two"),
    names = c("subject", "subject")
  )
  expect_error(job + track(tags = duplicate_names), "names")
  expect_error(job + track(tags = setNames(list("value"), "")), "names")
  expect_error(job + track(tags = setNames(list("value"), "not valid")), "names")
  expect_error(job + track(tags = list(subject = c("one", "two"))), "scalar")
  expect_error(job + track(tags = list(subject = list("nested"))), "scalar")
})

test_that("track accepts an empty tag list", {
  job <- rjob("tracked") + track(tags = list())

  expect_identical(job@.tracking@tags, list())
})

test_that("tracking is disabled by default and NA disables it", {
  expect_true(.get_validator_defaults("tracking")$allow_na)
  expect_false(.get_validator_defaults("tracking")$allow_missing)
  expect_error(.validate_tracking(NULL), "missing")
  expect_silent(.validate_tracking(NA))
  expect_error(
    rjob("tracked") + class_job_update(
      updates = list(.tracking = class_pb_tracking(enabled = NA))
    ),
    "enabled"
  )

  tracked <- rjob("tracked") + track(tags = list(run = 1L))
  untracked <- tracked + class_job_update(
    updates = list(.tracking = NA)
  )

  expect_true(S7::S7_inherits(untracked@.tracking, class_pb_tracking))
  expect_false(untracked@.tracking@enabled)
})
