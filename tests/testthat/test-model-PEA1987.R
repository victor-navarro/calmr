des <- data.frame(g = "X", s1 = "10A>B")

test_that("helper function for configural mappings works", {
  # elemental design with no compounds
  d1 <- data.frame(g = "X", s1 = "10A>B")
  des <- parse_design(d1)
  cdes <- .elem_to_config_mapping(des)
  expect_equal(cdes@mapping$period_nominals, des@mapping$period_nominals)

  # configural design
  d2 <- data.frame(g = "X", s1 = "10AB>B/10BA")
  des <- parse_design(d2)
  cdes <- .elem_to_config_mapping(des)
  expect_equal(cdes@mapping$period_nominals$`AB>B`$`AB`, "AB")
  expect_equal(cdes@mapping$period_nominals$`AB>B`$`B`, "B")
  expect_equal(cdes@mapping$period_nominals$`BA`$`BA`, "AB") # should sort elements
})

test_that("betas work", {
  des <- data.frame(g = "X", s1 = "10AB>BC>CD")
  pars <- get_parameters(des, model = "PEA1987")
  pars$betas[1] <- 0.1
  res_low <- results(run_experiment(
    des,
    parameters = pars,
    outputs = "associations",
    model = "PEA1987",
    seed = 0
  ))$associations
  res_low <- res_low[res_low$s1 == "A" & res_low$s2 == "B", "value"]
  res_low <- res_low[nrow(res_low)]
  pars$alphas[1] <- 0.8
  res_high <- results(run_experiment(
    des,
    parameters = pars,
    outputs = "associations",
    model = "PEA1987",
    seed = 0
  ))$associations
  res_high <- res_high[res_high$s1 == "A" & res_high$s2 == "B", "value"]
  res_high <- res_high[nrow(res_high)]
  expect_true(res_high > res_low)
})


test_that("betas work", {
  pars <- get_parameters(des, model = "PEA1987")
  pars$betas[1] <- 0.1
  res_low <- results(run_experiment(
    des,
    parameters = pars,
    outputs = "associations",
    model = "PEA1987",
    seed = 0
  ))$associations
  res_low <- res_low[res_low$s1 == "A" & res_low$s2 == "B", "value"]
  res_low <- res_low[nrow(res_low)]

  pars$alphas[1] <- 0.8
  res_high <- results(run_experiment(
    des,
    parameters = pars,
    outputs = "associations",
    model = "PEA1987",
    seed = 0
  ))$associations
  res_high <- res_high[res_high$s1 == "A" & res_high$s2 == "B", "value"]
  res_high <- res_high[nrow(res_high)]
  expect_true(res_high > res_low)
})


test_that("lambdas work", {
  des <- data.frame(g = "X", s1 = "30A>B")
  pars <- get_parameters(des, model = "PEA1987")
  pars$lambdas[2] <- 0.1
  res_low <- results(run_experiment(
    des,
    parameters = pars,
    outputs = "associations",
    model = "PEA1987",
    seed = 0
  ))$associations
  res_low <- res_low[res_low$s1 == "A" & res_low$s2 == "B", "value"]
  res_low <- res_low[nrow(res_low)]

  pars$lambdas[2] <- 0.8
  res_high <- results(run_experiment(
    des,
    parameters = pars,
    outputs = "associations",
    model = "PEA1987",
    seed = 0
  ))$associations
  res_high <- res_high[res_high$s1 == "A" & res_high$s2 == "B", "value"]
  res_high <- res_high[nrow(res_high)]

  # res_high should have a greater asymptote
  expect_true(res_high > res_low)
})

# a more complicated design with a compound
des <- data.frame(g = c("X", "Y"), s1 = c("30AX>B/30A", "30A>B/30AX"))

test_that("betas_off do not affect target stimulus association", {
  pars <- get_parameters(des, model = "PEA1987")
  res_default <- results(run_experiment(
    des,
    parameters = pars,
    outputs = "associations",
    model = "PEA1987",
    seed = 0
  ))$associations
  res_default <- res_default[
    res_default$s1 %in% c("A", "X") & res_default$s2 == "B",
    "value"
  ]
  pars$betas_off[c("A", "X")] <- 0.0
  res_no_off <- results(run_experiment(
    des,
    parameters = pars,
    outputs = "associations",
    model = "PEA1987",
    seed = 0
  ))$associations
  res_no_off <- res_no_off[
    res_no_off$s1 %in% c("A", "X") & res_no_off$s2 == "B",
    "value"
  ]
  expect_equal(res_default, res_no_off)
})

test_that("betas_on do not affect target stimulus association", {
  pars <- get_parameters(des, model = "PEA1987")
  res_default <- results(run_experiment(
    des,
    parameters = pars,
    outputs = "associations",
    model = "PEA1987",
    seed = 0
  ))$associations
  res_default <- res_default[
    res_default$s1 %in% c("A", "X") & res_default$s2 == "B",
    "value"
  ]
  pars$betas_on[c("A", "X")] <- 0.0
  res_no_on <- results(run_experiment(
    des,
    parameters = pars,
    outputs = "associations",
    model = "PEA1987",
    seed = 0
  ))$associations
  res_no_on <- res_no_on[
    res_no_on$s1 %in% c("A", "X") & res_no_on$s2 == "B",
    "value"
  ]
  expect_equal(res_default, res_no_on)
})
