#' @noRd
methods::setClass(
  "PEA1987",
  representation(ev = "matrix", iv = "matrix"),
  contains = "CalmrModel",
  prototype = methods::prototype(
    model_name = "PEA1987",
    outputs = c("associations", "pools", "responses"),
    parameters = list(),
    default_parameters = list(
      name = c(
        "betas",
        "lambdas",
        "rhos"
      ),
      default_value = c(0.4, 1.0, 1.0),
      is_global = c(
        FALSE,
        FALSE,
        FALSE
      )
    ),
    .internal_states = c("parameters", "ev", "iv"),
    .is_timed = FALSE,
    .exp_augmentation_fn = NULL,
    .des_augmentation_fn = .elem_to_config_mapping,
    .par_augmentation_fn = .pearce_parameters,
    .associations = "associations",
    .dnames_map = list(
      "associations" = c("s1", "s2"),
      "pools" = c("s1"),
      "responses" = c("s1", "s2")
    ),
    .parse_map = list(
      "associations" = .parse_typed,
      "pools" = .parse_2d,
      "responses" = .parse_nd
    ),
    .formula_map = list(
      "associations" = c("s2", "type"),
      "pools" = c(),
      "responses" = "s2"
    ),
    .plots_map = list(
      "associations" = plot_targeted_typed_trials,
      "pools" = plot_trials,
      "responses" = plot_targeted_trials
    )
  )
)

#' @rdname CalmrModel-methods
setMethod(
  "run",
  "PEA1987",
  function(object, experience, mapping, ...) {
    # assert the model has parameters
    .assert_has_parameters(object)
    parameters <- object@parameters

    # No functional stimuli check
    .assert_no_functional(mapping)

    # data initialization
    ntrials <- length(experience$tp)
    stim_names <- mapping$conf_unique_nominal_stimuli

    ev <- object@ev
    iv <- object@iv

    if (!nrow(ev)) {
      ev <- .gen_ss_weights(stim_names)
    } else {
      ev <- .expand_ss_weights(object@ev, stim_names)
    }

    if (!nrow(iv)) {
      iv <- .gen_ss_weights(stim_names)
    } else {
      iv <- .expand_ss_weights(object@iv, stim_names)
    }

    stim_names <- rownames(ev)

    # Calculate the generalization weights
    gw <- .get_pearce_similarities(parameters$rhos)

    browser()

    evs <- ivs <- res <- ris <- rs <- array(
      NA,
      dim = c(ntrials, dim(ev)),
      dimnames = list(NULL, stim_names, stim_names)
    )

    for (t in 1:ntrials) {
      # get pointers
      tn <- experience$tn[t]
      # get nominal, and onehot stimuli
      oh_fstims <- mapping$conf_trial_ohs[[tn]]

      # generate responses
      ev[] <- rnorm(prod(dim(ev)))
      diag(ev) <- 0
      # response is net direct and generalised expectations
      re <- ev * oh_fstims + (gw %*% ev) * oh_fstims
      ri <- iv * oh_fstims + (gw %*% iv) * oh_fstims
      r <- re - ri

      # save data
      evs[t, , ] <- ev
      ivs[t, , ] <- iv
      res[t, , ] <- re
      ris[t, , ] <- ri
      rs[t, , ] <- r

      # learn if we need to
      if (!experience$is_test[t]) {
        # we maintain the directionality of learning
        trial_periods <- length(mapping$conf_period_functionals[[tn]])

        for (p in seq_len(trial_periods)) {
          p2 <- min(p + 1, trial_periods) # clamp
          # gather the nominals for the periods
          pnominals <- union(
            mapping$conf_period_nominals[[tn]][[p]],
            mapping$conf_period_nominals[[tn]][[p2]]
          )

          # set parameters for learning
          plambdas <- pbetas <-
            stats::setNames(rep(0, length(stim_names)), stim_names)
          browser()
          plambdas[pnominals] <- parameters$lambdas[pnominals]
          pbetas[pnominals] <- parameters$betas_ex[pnominals]
          # get period onehot stimuli
          p_ohs <- mapping$conf_period_ohs[[tn]][[p]]

          # calculate period expectation
          pee <- p_ohs %*% ev
          pie <- p_ohs %*% iv
          ev * oh_fstims + (gw %*% ev) * oh_fstims

          pne <- pee - pie # net

          # association deltas
          # excitatory
          ed <- p_ohs *
            parameters$alphas %*%
              t(
                plambdas * parameters$betas_ex
              )
          # only learn when expectation expectation is lower than lambda
          ed <- t(
            t(ed) *
              as.numeric(
                (plambdas - pne) > 0
              )
          )
          # inhibitory ; hack to collapse ne into a numeric
          id <- p_ohs *
            parameters$alphas %*%
              t(
                (plambdas - as.numeric(pne)) * parameters$betas_in
              )
          # only learn when expectation is higher than lambda
          id[id > 0] <- 0
          id <- abs(id)
          diag(ed) <- diag(id) <- 0

          # learn
          ev <- ev + ed
          iv <- iv + id

          # alpha deltas
          alphasd <- p_ohs %*% abs(parameters$gammas * (plambdas - pne))
          diag(alphasd) <- 0
          # Need to be careful here, as there is no decay for absent stimuli
          talphasd <- (1 - parameters$thetas) *
            parameters$alphas +
            parameters$thetas * rowSums(alphasd)
          # update just what was seen
          parameters$alphas[pnominals] <- talphasd[pnominals]
          # apply lower limit on parameters$alphas
          parameters$alphas[] <- sapply(
            seq_len(length(stim_names)),
            function(i) {
              max(parameters$min_alphas[i], parameters$alphas[i])
            }
          )
          # apply upper limit on parameters$alphas
          parameters$alphas[] <- sapply(
            seq_len(length(stim_names)),
            function(i) {
              min(parameters$max_alphas[i], parameters$alphas[i])
            }
          )
        }
      }
    }
    object@parameters <- parameters
    object@ev <- ev
    object@iv <- iv
    object@.last_experience <- experience
    object@.last_raw_results <- list(
      associations = list(EV = evs, IV = ivs),
      pools = ps,
      responses = rs
    )
    object
  }
)
