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
})

test_that("betas work", {
  des <- data.frame(g = "X", s1 = "4A>B/4C>D")
  pars <- get_parameters(des, model = "PEA1987")
  pars$betas["B"] <- 0.1
  res <- results(run_experiment(
    des,
    parameters = pars,
    outputs = "associations",
    model = "PEA1987",
    seed = 0
  ))$associations
  low <- res[res$s1 == "A" & res$s2 == "B" & res$type == "EV", "value"]
  high <- res[res$s1 == "C" & res$s2 == "D" & res$type == "EV", "value"]
  expect_true(high[nrow(high)] > low[nrow(low)])
})

test_that("lambdas work", {
  des <- data.frame(g = "X", s1 = "4A>B/4C>D")
  pars <- get_parameters(des, model = "PEA1987")
  pars$lambdas["B"] <- 0.4
  res <- results(run_experiment(
    des,
    parameters = pars,
    outputs = "associations",
    model = "PEA1987",
    seed = 0
  ))$associations
  low <- res[res$s1 == "A" & res$s2 == "B" & res$type == "EV", "value"]
  high <- res[res$s1 == "C" & res$s2 == "D" & res$type == "EV", "value"]
  expect_true(high[nrow(high)] > low[nrow(low)])
})

test_that("the model generalises", {
  des <- data.frame(g = "X", s1 = "4AB>C/4#BD")
  pars <- get_parameters(des, model = "PEA1987")
  res <- results(run_experiment(
    des,
    parameters = pars,
    outputs = "responses",
    model = "PEA1987",
    seed = 0
  ))$responses
  net <- max(res[res$s1 == "BD" & res$s2 == "C" & res$type == "NET"]$value)
  expect_true(net > 0)
})

test_that("rhos work", {
  des <- data.frame(g = "X", s1 = "4A>C/4#XA/4#YA")
  pars <- get_parameters(des, model = "PEA1987")
  # if for some reason, generalisation was greater for one compound than another
  pars$rhos["XA", "A"] <- 0.5
  res <- results(run_experiment(
    des,
    parameters = pars,
    outputs = "responses",
    model = "PEA1987",
    seed = 0
  ))$responses
  low <- max(res[res$s1 == "XA" & res$s2 == "C" & res$type == "NET"]$value)
  high <- max(res[res$s1 == "YA" & res$s2 == "C" & res$type == "NET"]$value)
  expect_true(high > low)
})

test_that("the model predicts one-trial overshadowing", {
  des <- data.frame(g = "X", s1 = "1AX>C/1Y>C", s2 = "1#X/1#Y")
  pars <- get_parameters(des, model = "PEA1987")
  res <- results(run_experiment(
    des,
    parameters = pars,
    outputs = "responses",
    model = "PEA1987",
    seed = 0
  ))$responses
  net_X <- max(res[res$s1 == "X" & res$s2 == "C" & res$type == "NET"]$value)
  net_Y <- max(res[res$s1 == "Y" & res$s2 == "C" & res$type == "NET"]$value)
  expect_true(net_X < net_Y)
})

test_that("the model works with complex stimuli", {
  df <- data.frame(
    Group = "X",
    P1 = "2A(COMP)>(US)/2#(COMP)/2#C"
  )
  pars <- get_parameters(df, model = "PEA1987")
  res <- results(run_experiment(
    df,
    parameters = pars,
    outputs = "responses",
    model = "PEA1987",
    seed = 0
  ))$responses
  gen <- with(
    res,
    max(value[
      s1 == "COMP" & s2 == "US" & type == "NET" & trial_type == "#(COMP)"
    ])
  )
  expect_true(gen > 0)
  nogen <- with(
    res,
    max(value[
      s1 == "C" & s2 == "US" & type == "NET" & trial_type == "#C"
    ])
  )
  expect_true(nogen == 0)
})
