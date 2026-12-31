# An assortment of functions to support models

# Generate a matrix with named columns and rows
.gen_ss_weights <- function(stims, default_val = 0) {
  array(default_val, dim = rep(length(stims), 2), dimnames = list(stims, stims))
}

# Expand a matrix with named columns and rows to match the given stimuli
.expand_ss_weights <- function(mat, stims, default_val = 0) {
  # get names of the matrix
  old_stims <- rownames(mat)
  # get the difference
  diff_stims <- setdiff(stims, old_stims)
  # if the matrix is already expanded, return it
  if (length(diff_stims) == 0) {
    return(mat)
  }
  full_stims <- c(old_stims, diff_stims)
  # create a new matrix with the new stimuli
  new_mat <- .gen_ss_weights(full_stims, default_val = default_val)
  # copy the old values to the new matrix
  new_mat[old_stims, old_stims] <- mat
  # return the new matrix
  new_mat
}

# Generate a three dimensional matrix with named axes
.gen_os_values <- function(stims, default_val = -1) {
  array(
    default_val,
    dim = rep(length(stims), 3),
    dimnames = list(stims, stims, stims)
  )
}

# Expand a three dimensional matrix with named axes to match the given stimuli
.expand_os_weights <- function(mat, stims, default_val = -1) {
  # get names of the matrix
  old_stims <- rownames(mat)
  # get the difference
  diff_stims <- setdiff(stims, old_stims)
  # if the matrix is already expanded, return it
  if (length(diff_stims) == 0) {
    return(mat)
  }
  full_stims <- c(old_stims, diff_stims)
  # create a new matrix with the new stimuli
  new_mat <- .gen_os_values(full_stims, default_val = default_val)
  # copy the old values to the new matrix
  new_mat[old_stims, old_stims, old_stims] <- mat
  # return the new matrix
  new_mat
}


# Carries out a comparison process in a recursive manner
.comparator_proc <- function(
  act,
  i,
  j,
  K,
  o,
  gammas,
  order,
  debug = FALSE
) {
  ks <- setdiff(K, c(i, j))
  if (order && length(ks) > 0) {
    # order > 0
    val <- act[i, j] -
      sum(
        gammas[ks] *
          o[i, ks, j] *
          # recursion from i to k (link 2)
          sapply(ks, function(x) {
            .comparator_proc(
              act = act,
              i = i,
              j = x,
              K = K,
              o = o,
              gammas = gammas,
              order = order - 1,
              debug = debug
            )
          }) *
          # recursion from k to j (link 3)
          sapply(ks, function(x) {
            .comparator_proc(
              act = act,
              i = x,
              j = j,
              K = K,
              o = o,
              gammas = gammas,
              order = order - 1,
              debug = debug
            )
          })
      )
  } else {
    # order 0; recursion stops here
    val <- act[i, j] -
      sum(gammas[ks] * o[i, ks, j] * act[i, ks] * act[ks, j])
  }
  if (debug) {
    message(
      "Order:",
      order,
      "\n",
      "To ",
      j,
      " via ",
      i,
      " against ",
      ks,
      "\n"
    )
  }
  if (debug) {
    message("Link value:", val, "\n")
  }
  val
}

# Carries out a comparison process in a recursive manner,
# but dropping previous i from link 3
.witnauer_comparator_proc <- function(
  act,
  i,
  j,
  K,
  o,
  gammas,
  order,
  debug = FALSE
) {
  ks <- setdiff(K, c(i, j))
  if (order && length(ks) > 0) {
    # order > 0
    val <- act[i, j] -
      sum(
        gammas[ks] *
          o[i, ks, j] *
          # recursion from i to k (link 2)
          sapply(ks, function(x) {
            .witnauer_comparator_proc(
              act = act,
              i = i,
              j = x,
              K = K,
              o = o,
              gammas = gammas,
              order = order - 1,
              debug = debug
            )
          }) *
          # recursion from k to j (link 3)
          sapply(ks, function(x) {
            .witnauer_comparator_proc(
              act = act,
              i = x,
              j = j,
              K = setdiff(K, i),
              o = o,
              gammas = gammas,
              order = order - 1,
              debug = debug
            )
          })
      )
  } else {
    # order 0; recursion stops here
    val <- act[i, j] -
      sum(gammas[ks] * o[i, ks, j] * act[i, ks] * act[ks, j])
  }
  if (debug) {
    message(
      "Order:",
      order,
      "\n",
      "To ",
      j,
      " via ",
      i,
      " against ",
      ks,
      "\n"
    )
  }
  if (debug) {
    message("Link value:", val, "\n")
  }
  val
}

#### Mappings ####
# Converts element-level mapping to configural-level mapping
.elem_to_config_mapping <- function(design) {
  mapping <- design@mapping
  # we get the period nominals/functionals first
  pfuncs <- .period_compounds(mapping$period_functionals)
  pnomis <- .period_compounds(mapping$period_nominals)
  # trial level
  # make at the trial level
  tfuncs <- lapply(pfuncs, function(t) {
    unique(unlist(t, use.names = FALSE))
  })
  tnomis <- lapply(pnomis, function(t) {
    unique(unlist(t, use.names = FALSE))
  })
  # get unique stimuli
  ufunc <- sort(unique(unlist(pfuncs)))
  unomi <- sort(unique(unlist(pnomis)))
  # remake one hots
  period_onehots <- lapply(pfuncs, function(t) {
    lapply(t, .one_hot, stimnames = ufunc)
  })
  # trial based
  trial_onehots <- lapply(tfuncs, function(t) {
    .one_hot(unique(unlist(t)), stimnames = ufunc)
  })

  # add configural to element mapping (functional)
  fconf2elem <- list()
  nconf2elem <- list()
  for (t in seq_along(pfuncs)) {
    for (p in seq_along(pfuncs[[t]])) {
      fcon <- names(pfuncs[[t]][p])
      ncon <- names(pnomis[[t]][p])
      if (!(fcon %in% fconf2elem)) {
        fconf2elem[[fcon]] <- mapping$period_functionals[[t]][[p]]
      }
      if (!(ncon %in% nconf2elem)) {
        nconf2elem[[ncon]] <- mapping$period_nominals[[t]][[p]]
      }
    }
  }

  # complex stimulus compat: strip parentheses from maps
  names(fconf2elem) <- lapply(names(fconf2elem), function(x) {
    gsub("\\(|\\)", "", x)
  })
  names(nconf2elem) <- lapply(names(nconf2elem), function(x) {
    gsub("\\(|\\)", "", x)
  })

  # overwrite
  mapping$unique_functional_stimuli <- ufunc
  mapping$unique_nominal_stimuli <- unomi
  mapping$period_functionals <- pfuncs
  mapping$period_nominals <- pnomis
  mapping$trial_functionals <- tfuncs
  mapping$trial_nominals <- tnomis
  mapping$period_ohs <- period_onehots
  mapping$trial_ohs <- trial_onehots
  mapping$func_conf_to_elem <- fconf2elem
  mapping$nomi_conf_to_elem <- nconf2elem
  design@mapping <- mapping
  design
}
# Helper for the function above
.period_compounds <- function(period_stim) {
  lapply(period_stim, function(trial) {
    lapply(trial, function(period) {
      paste0(period, collapse = "")
    })
  })
}

# Convenience function to get all similarities in a design's mapping
.get_pearce_similarities <- function(rhos) {
  # Note: Rhos are stimulus based, and meant to represent how many stimulus elements corresponding to each element of a configural cue are active at any time.
  stims <- rownames(rhos)
  nstim <- length(stims)

  sims <- array(0, dim = c(nstim, nstim), dimnames = list(stims, stims))
  for (i in stims) {
    for (j in stims) {
      if (i != j) {
        sims[i, j] <- .pearce_similarity(
          rhos[i, j],
          rhos[i, i],
          rhos[j, j]
        )
      }
    }
  }
  sims
}

# Pearce 1987 similarity function; helper for the function above.s
.pearce_similarity <- function(p_com, p_i, p_j) {
  p_com / p_i * p_com / p_j
}

# Parameter augmentation function for the PEA1987 model
.pearce_parameters <- function(parameters, design, model) {
  # Basic parameter parsing asks whether the parameter is stimulus-based or global
  # But, all stimulus-based parameters assume elemental representation
  # This function parses the design into configural compounds
  # And then sets simple activations based on the elemental representations of the stimuli
  design <- .assert_parsed_design(design)
  design <- .elem_to_config_mapping(design)

  stims <- design@mapping$unique_nominal_stimuli
  for (par in c("betas", "lambdas")) {
    parameters[[par]] <- setNames(
      rep(parameters[[par]][1], length(stims)),
      stims
    )
  }
  # and now we calculate the rhos based on elemental representations of the compounds
  rhos <- array(
    NA,
    dim = c(length(stims), length(stims)),
    dimnames = list(stims, stims)
  )
  map <- design@mapping$nomi_conf_to_elem
  for (i in stims) {
    for (j in stims) {
      rhos[i, j] <- length(intersect(map[[i]], map[[j]]))
    }
  }
  parameters$rhos <- rhos
  parameters
}


#### Unused ####
# Softmax function
.soft <- function(acts, temp = 1) {
  acts <- acts - max(acts)
  return(exp(acts * temp) / sum(exp(acts * temp)))
}
