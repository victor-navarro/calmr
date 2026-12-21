# use a sequential plan if there is a ENV variable for github actions and
# the platform is mac-os, because the github runner fails with multisession

set_plan <- function() {
  cl <- NULL
  if (
    nchar(Sys.getenv("GITHUB_PAT")) > 0 &&
      Sys.info()["sysname"] == "Darwin"
  ) {
    future::plan(future::sequential)
  } else {
    pkg_path <- normalizePath(testthat::test_path("..", ".."))
    cl <- parallel::makeCluster(2)
    parallel::clusterCall(
      cl,
      function(p) pkgload::load_all(p, quiet = TRUE),
      pkg_path
    )
    future::plan(future::cluster, workers = cl)
  }
  cl
}

close_plan <- function(cl) {
  if (!is.null(cl)) {
    parallel::stopCluster(cl)
  }
  future::plan(future::sequential)
}

df <- data.frame(
  Group = c("True"),
  P1 = c("!2AB(US)/2AC")
)
pars <- get_parameters(df, model = "RW1972")

args <- make_experiment(df, model = "RW1972", parameters = pars, iterations = 2)

test_that("make_experiment can be run in parallel", {
  cl <- set_plan()
  on.exit(close_plan(cl))
  args <- make_experiment(
    df,
    model = "RW1972",
    parameters = pars,
    iterations = 2
  )
  expect_equal(length(args), 2)
})

test_that("run_experiment can be run/parsed/aggregated in parallel", {
  cl <- set_plan()
  on.exit(close_plan(cl))
  exp <- run_experiment(args)
  expect_named(results(exp))
})


test_that(".parallel_standby message works", {
  cl <- set_plan()
  on.exit(close_plan(cl))
  pb <- progressr::progressor(1)
  expect_silent(progressr::with_progress({
    calmr:::.parallel_standby(pb)
    for (p in 1) {
      pb()
    }
  }))
})

test_that("parallel experiments can be run with custom models", {
  # read model definition from file
  mod_path <- "support_files/OJA_demo_class.R"
  expect_true(file.exists(mod_path))

  cl <- set_plan()
  on.exit(close_plan(cl))

  exp <- make_experiment(
    df,
    model = "OJA",
    parameters = get_parameters(df, model = "OJA"),
    iterations = 10,
    .callback_fn = function() {
      source(mod_path)
    }
  )
  expect_named(results(run_experiment(exp, .callback_fn = function() {
    source(mod_path)
  })))
})
