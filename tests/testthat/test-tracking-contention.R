test_that("only SQLite contention gets bounded exponential backoff", {
  limits <- numeric()
  local_mocked_bindings(.tracking_jitter = function(upper) {
    limits <<- c(limits, upper)
    0
  })

  messages <- c("database is locked", "database table is locked: job_tracking",
                "database schema is locked: main", "SQLITE_BUSY_SNAPSHOT",
                "SQLITE_LOCKED_SHAREDCACHE")
  result <- .tracking_retry(40, function(deadline) {
    i <- length(limits) + 1L
    if (i <= length(messages)) stop(messages[i])
    "ready"
  })
  expect_identical(result, "ready")
  expect_equal(limits, c(0.5, 1, 2, 4, 4))

  limits <- numeric()
  busy <- simpleError("database is busy")
  action <- function(deadline) stop(busy)
  expect_identical(tryCatch(.tracking_retry(40, action), error = identity), busy)
  expect_length(limits, 39L)

  limits <- numeric()
  expect_identical(tryCatch(.tracking_retry(0, action), error = identity), busy)
  for (msg in c("no such table: SQLITE_BUSY", "UNIQUE constraint failed", "disk I/O error")) {
    err <- simpleError(msg)
    expect_identical(
      tryCatch(.tracking_retry(40, function(deadline) stop(err)), error = identity),
      err
    )
  }
  expect_length(limits, 0L)
})

test_that("backoff leaves the analysis RNG alone and honors the elapsed budget", {
  withr::local_seed(42)
  seed <- .Random.seed
  delays <- replicate(12, .tracking_jitter(0.2))
  expect_true(all(delays >= 0 & delays < 0.2))
  expect_identical(.Random.seed, seed)

  attempts <- 0L
  local_mocked_bindings(.tracking_jitter = function(upper) {
    expect_lte(upper, 0.1 + 1e-8)
    upper + 0.02
  })
  expect_error(.tracking_retry(0.1, function(deadline) {
    attempts <<- attempts + 1L
    stop("database is locked")
  }), "database is locked")
  expect_identical(attempts, 1L)
})

test_that("busy commit rolls back and disconnects before retrying registration", {
  backend <- class_tracking_sqlite(db = tempfile(fileext = ".sqlite"), timeout = 5)
  tracking_init(backend)
  reader <- .tracking_connect(backend)
  on.exit(DBI::dbDisconnect(reader))
  # A reader in rollback journal mode permits BEGIN IMMEDIATE and INSERT,
  # but prevents the writer from promoting its lock at COMMIT.
  DBI::dbGetQuery(reader, "PRAGMA journal_mode = DELETE")
  DBI::dbBegin(reader)
  DBI::dbGetQuery(reader, "SELECT * FROM job_tracking")

  connect <- .tracking_connect
  writers <- list()
  local_mocked_bindings(
    .tracking_connect = function(backend) {
      connection <- connect(backend)
      writers[[length(writers) + 1L]] <<- connection
      connection
    },
    .tracking_jitter = function(upper) {
      expect_false(DBI::dbIsValid(writers[[1L]]))
      DBI::dbRollback(reader)
      # The other connection can now write, and sees no partial rows.
      DBI::dbExecute(reader, "BEGIN IMMEDIATE")
      expect_equal(DBI::dbGetQuery(reader, "SELECT count(*) FROM job_tracking")[[1]], 0)
      DBI::dbCommit(reader)
      0
    }
  )

  jobs <- data.frame(object_id = c("a", "b"), scheduler_name = "slurm",
                     scheduler_job_id = c("101", "102"))
  edges <- data.frame(upstream_object_id = "a", downstream_object_id = "b",
                      signal = "afterok")
  ids <- tracking_register(backend, jobs, edges, tags = list(a = list(run = "1")))
  expect_length(writers, 2L)
  expect_false(DBI::dbIsValid(writers[[2L]]))
  saved <- tracking_query(backend)
  expect_identical(unname(ids), saved$rows$row_id)
  expect_equal(nrow(saved$rows), 2L)
  expect_equal(nrow(saved$edges), 1L)
  expect_equal(nrow(saved$tags), 1L)
})

test_that("locked reads retry on a new snapshot without consuming ID polls", {
  backend <- class_tracking_sqlite(db = tempfile(fileext = ".sqlite"), timeout = 5)
  tracking_init(backend)
  job <- data.frame(object_id = "a", scheduler_name = "slurm", scheduler_job_id = "51")
  id <- tracking_register(backend, job)[[1]]
  writer <- .tracking_connect(backend)
  on.exit(DBI::dbDisconnect(writer))
  DBI::dbGetQuery(writer, "PRAGMA journal_mode = DELETE")

  retries <- 0L
  local_mocked_bindings(.tracking_jitter = function(upper) {
    retries <<- retries + 1L
    DBI::dbCommit(writer)
    0
  })
  DBI::dbExecute(writer, "BEGIN EXCLUSIVE")
  DBI::dbExecute(writer, "UPDATE job_tracking SET status = 'RUNNING'")
  expect_identical(tracking_query(backend)$rows$status, "RUNNING")
  DBI::dbExecute(writer, "BEGIN EXCLUSIVE")
  expect_identical(tracking_pending(backend)$status, "RUNNING")
  DBI::dbExecute(writer, "BEGIN EXCLUSIVE")
  expect_identical(tracking_resolve_id(backend, "51", retries = 0), id)
  expect_identical(retries, 3L)
})

test_that("a retried writer rechecks status and cannot cascade a stale failure", {
  backend <- class_tracking_sqlite(db = tempfile(fileext = ".sqlite"), timeout = 5)
  tracking_init(backend)
  jobs <- data.frame(object_id = c("a", "b"), scheduler_name = "slurm",
                     scheduler_job_id = c("101", "102"))
  edges <- data.frame(upstream_object_id = "a", downstream_object_id = "b",
                      signal = "afterok")
  ids <- tracking_register(backend, jobs, edges)
  writer <- .tracking_connect(backend)
  on.exit(DBI::dbDisconnect(writer))
  DBI::dbExecute(writer, "BEGIN IMMEDIATE")
  DBI::dbExecute(writer, "UPDATE job_tracking SET status = 'COMPLETED' WHERE object_id = 'a'")
  local_mocked_bindings(.tracking_jitter = function(upper) {
    DBI::dbCommit(writer)
    0
  })
  expect_false(tracking_update(backend, ids[["a"]], "FAILED", "JOB",
                               expected_status = "QUEUED", cascade = TRUE))
  expect_identical(tracking_query(backend)$rows$status, c("COMPLETED", "QUEUED"))
})

test_that("zero timeout disables retries and the native lock wait", {
  withr::local_options(hpcR.tracking_timeout = 0)
  backend <- class_tracking_sqlite(db = tempfile(fileext = ".sqlite"))
  tracking_init(backend)
  native_timeout <- function(con) DBI::dbGetQuery(con, "PRAGMA busy_timeout")[[1]]
  expect_equal(.tracking_with_transaction(backend, native_timeout), 0)
  backend@timeout <- 10
  expect_equal(.tracking_with_transaction(backend, native_timeout), 250)
  backend@timeout <- 0
  blocker <- .tracking_connect(backend)
  on.exit(DBI::dbDisconnect(blocker))
  DBI::dbExecute(blocker, "BEGIN IMMEDIATE")
  local_mocked_bindings(.tracking_jitter = function(upper) stop("unexpected retry"))
  expect_error(tracking_init(backend), "database is locked")
  DBI::dbRollback(blocker)
  expect_no_error(tracking_init(backend))
})
