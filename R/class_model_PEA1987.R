#' @noRd
methods::setClass(
  "PEA1987",
  representation(ev = "matrix", iv = "matrix"),
  contains = "CalmrModel",
  prototype = methods::prototype(
    model_name = "PEA1987",
    outputs = c("associations", "responses"),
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
      "responses" = c("s1", "s2")
    ),
    .parse_map = list(
      "associations" = .parse_typed,
      "responses" = .parse_typed
    ),
    .formula_map = list(
      "associations" = c("s2", "type"),
      "responses" = c("s2", "type")
    ),
    .plots_map = list(
      "associations" = plot_targeted_typed_trials,
      "responses" = plot_targeted_typed_trials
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
    stim_names <- mapping$unique_nominal_stimuli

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

    evs <- ivs <- res <- ris <- rs <- array(
      NA,
      dim = c(ntrials, dim(ev)),
      dimnames = list(NULL, stim_names, stim_names)
    )

    for (t in 1:ntrials) {
      # get pointers
      tn <- experience$tn[t]
      # get nominal, and onehot stimuli
      oh_fstims <- mapping$trial_ohs[[tn]]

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
        trial_periods <- length(mapping$period_functionals[[tn]])

        for (p in seq_len(trial_periods)) {
          p2 <- min(p + 1, trial_periods) # clamp

          # gather the nominals for the periods
          pnominals <- union(
            mapping$period_nominals[[tn]][[p]],
            mapping$period_nominals[[tn]][[p2]]
          )

          # set parameters for learning
          plambdas <- pbetas <-
            stats::setNames(rep(0, length(stim_names)), stim_names)
          plambdas[pnominals] <- parameters$lambdas[pnominals]
          pbetas[pnominals] <- parameters$betas[pnominals]
          # get period onehot stimuli
          p_ohs <- mapping$period_ohs[[tn]][[p]]
          # calculate period expectation + generalization
          pee <- (p_ohs %*% ev) + (p_ohs %*% (gw %*% ev))
          pie <- (p_ohs %*% iv) + (p_ohs %*% (gw %*% iv))
          pne <- pee - pie # net
          # error
          err <- plambdas - pne
          # calculate deltas
          d <- t(t(p_ohs %*% err) * pbetas)
          diag(d) <- 0
          # apply positive deltas to excitatory associations
          ed <- d
          ed[ed < 0] <- 0
          ev <- ev + ed
          # apply negative deltas to inhibitory associations
          id <- d
          id[id > 0] <- 0
          id <- abs(id)
          iv <- iv + id
        }
      }
    }
    object@parameters <- parameters
    object@ev <- ev
    object@iv <- iv
    object@.last_experience <- experience
    object@.last_raw_results <- list(
      associations = list(EV = evs, IV = ivs),
      responses = list(RE = res, RI = ris, NET = rs)
    )
    object
  }
)
