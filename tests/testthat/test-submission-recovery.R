test_that("partial submissions expose confirmed IDs and stop dispatch", {
  calls <- 0L
  local_mocked_bindings(.submit_job = function(...) {
    calls <<- calls + 1L
    switch(calls, "100", "101", failure())
  })
  a <- oneliner("true", "a")
  b <- oneliner("true", "b")
  c_job <- oneliner("true", "c")
  d <- oneliner("true", "d")
  workflow <- a %->% branch(b, c_job) %->% d
  ids <- names(workflow@sequence_graph@node_objects)

  for (failure in list(function() NULL, function() "", function() stop("transport error"))) {
    calls <- 0L
    err <- tryCatch(suppressMessages(submit(workflow)), error = identity)
    expect_s3_class(err, "hpcr_partial_submission")
    expect_identical(calls, 3L)
    expect_identical(names(err$submitted_ids), ids[1:2])
    expect_identical(unname(err$submitted_ids), c("100", "101"))
    expect_identical(err$failed_node, ids[3])
    expect_identical(err$not_attempted, ids[4])
    expect_match(conditionMessage(err), "100")
    expect_match(conditionMessage(err), "101")
    expect_identical(job_id(workflow), character())
  }
  expect_match(conditionMessage(err$parent), "transport error")
})

test_that("array waits retain expired outcomes but honor fresh task observations", {
  replies <- list()
  polls <- 0L
  local_mocked_bindings(.scheduler_query = function(...) {
    polls <<- polls + 1L
    c("JobID|State", replies[[polls]])
  })
  wait <- function(first, second) {
    polls <<- 0L
    replies <<- list(c(first, "42_2|RUNNING"), second)
    result <- wait_for_job("42", 0.1, 3, "slurm")
    expect_identical(polls, 2L)
    result
  }
  expect_false(wait("42_1|FAILED", "42_2|COMPLETED"))
  expect_false(wait("42_1|FAILED", "42|COMPLETED"))
  expect_true(wait("42_1|COMPLETED", "42|COMPLETED"))
  expect_false(wait("42_1|CANCELLED by 1", "42_2|COMPLETED"))
  expect_true(wait("42_1|COMPLETED", "42_2|COMPLETED"))
  expect_true(wait("42_1|FAILED", c("42_1|COMPLETED", "42_2|COMPLETED")))
  # A later, separate wait for the same parent starts with no history.
  polls <- 0L
  replies <- list("42_2|COMPLETED")
  expect_true(wait_for_job("42", 0.1, 3, "slurm"))
})

test_that("a missing active array task cannot silently become a success", {
  replies <- list(
    c("42_1|RUNNING", "42_2|RUNNING"),
    "42_2|COMPLETED",
    "42_1|FAILED"
  )
  polls <- 0L
  local_mocked_bindings(.scheduler_query = function(...) {
    polls <<- polls + 1L
    c("JobID|State", replies[[polls]])
  })
  expect_false(wait_for_job("42", 0.1, 3, "slurm"))
  expect_identical(polls, 3L)
})

test_that("changing a specification discards stale submission and compile data", {
  local_mocked_bindings(.submit_job = function(...) "123")
  job <- oneliner("true", "a")
  original <- suppressMessages(submit(compile(job)))
  changed <- suppressMessages(original + job_name("changed"))
  expect_identical(job_id(changed), character())
  expect_identical(changed@.compiled, class_pb_compiled())
  expect_no_match(paste(format(changed), collapse = " "), "Submitted")
  expect_identical(job_id(original + resources(n_cores = 2)), character())
  expect_identical(job_id(original + job_name("a")), "123")
  expect_identical(job_id(original), "123")
  expect_identical(original@.compiled@submission_input, "true")

  sequence <- suppressMessages(submit(job %->% oneliner("true", "b")))
  expect_length(job_id(sequence %->% oneliner("true", "c")), 0L)
  expect_length(job_id(sequence %->% branch(oneliner("true"), oneliner("true"))), 0L)
  expect_length(job_id(sequence), 2L)
})

test_that("IDs are independent of the user's RNG state", {
  withr::local_seed(123)
  seed <- .Random.seed
  first <- rjob("first")
  sequence <- job_sequence()
  copy <- clone(first, "copy")
  expect_identical(.Random.seed, seed)
  set.seed(123)
  second <- rjob("second")
  expect_false(identical(first@.metadata@object_id, second@.metadata@object_id))
  expect_false(identical(sequence@.metadata@object_id, job_sequence()@.metadata@object_id))
  expect_false(identical(copy@.metadata@object_id, clone(second, "copy")@.metadata@object_id))
  expect_length((first %->% second)@sequence_graph@node_objects, 2L)
})
