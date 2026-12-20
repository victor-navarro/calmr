## progressr::handlers(global = TRUE/FALSE) cannot enable or disable the
## global progress handler when condition handlers are active on the call
## stack, which is the case when running under 'testthat'. How progressr
## reports that has changed across versions (an error, or a silent no-op
## when there is nothing to remove).

test_that("calmr_verbosity can be turned on", {
  old_handlers <- progressr::handlers()
  on.exit(progressr::handlers(old_handlers), add = TRUE)
  try(calmr_verbosity(TRUE), silent = TRUE)
  handlers <- progressr::handlers()
  expect_length(handlers, 1L)
  expect_identical(
    handlers[[1]],
    progressr::handlers("progress", on_missing = "ignore")[[1]]
  )
})

test_that("calmr_verbosity can be turned off", {
  old_handlers <- progressr::handlers()
  on.exit(progressr::handlers(old_handlers), add = TRUE)
  try(calmr_verbosity(FALSE), silent = TRUE)
  handlers <- progressr::handlers()
  expect_length(handlers, 1L)
  expect_identical(handlers[[1]], progressr::handler_void)
})
