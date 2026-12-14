###############################################################################
# uncertainty.R
# Propagation of phosphorus measurement uncertainty through the
# multi-parameter population simulations of the Gammarus-Phosphorum project
# Author: Titouan Dionet
# Date: December 2026
###############################################################################

#' Propagate size-class phosphorus measurement uncertainty analytically
#'
#' @description
#' Quantifies how much of the variation in population-level phosphorus
#' content (percent of dry mass, biomass-weighted) reflects measurement
#' uncertainty in the size-class %P estimates, as opposed to the demographic
#' variation already explored in \code{multi_param_results}.
#'
#' For a given simulation, population-level %P is a fixed linear combination
#' of the five size-class %P values, weighted by each class's share of total
#' population biomass at the simulated stable stage distribution (SSD). The
#' variance that class-level measurement uncertainty propagates to
#' population-level %P therefore follows directly from the already-stored
#' SSD and total biomass, without re-running the demographic model:
#' \deqn{Var(\%P_{pop}) = \sum_i w_i^2 \cdot Var(\%P_i)}
#' with \eqn{w_i = biomass_i \cdot SSD_i / total\_biomass}, \eqn{biomass_i}
#' the fixed per-class biomass used to build \code{stoichiometry_array}, and
#' \eqn{Var(\%P_i)} the measurement uncertainty on the class mean (squared
#' \code{sem_percentP}) or on a new replicate draw (squared
#' \code{sd_percentP}).
#'
#' @param multi_param_results A data.table produced by the multi-parameter
#'   simulation, containing at minimum \code{theta}, the stable-stage
#'   distribution columns (named \code{SSD_<class>} for each entry of
#'   \code{class_names}), \code{mean_biomass} and \code{mean_percentP}.
#' @param stoichiometry_array The fixed stoichiometry matrix used for the
#'   simulations (as built in the \code{mat_sto} target), with one row per
#'   size class, in the same order as \code{class_names}, and a
#'   \code{biomass} column.
#' @param class_uncertainty A data.table as returned by
#'   \code{calculate_phosphorus_class_uncertainty}, with one row per size
#'   class in the same order as \code{class_names}, and columns
#'   \code{sem_percentP} and \code{sd_percentP}.
#' @param class_names Character vector of size class names, giving the row
#'   order shared by \code{stoichiometry_array} and \code{class_uncertainty}.
#'   Default is \code{c("J1", "J2", "A1", "A2", "A3")}.
#'
#' @return A copy of \code{multi_param_results} with two additional columns:
#'   \code{sd_meas_sem}, the standard deviation induced on population-level
#'   %P by uncertainty in the class-mean %P estimates, and
#'   \code{sd_meas_sd}, the standard deviation induced by between-replicate
#'   variability (a more conservative estimate of measurement uncertainty).
#'
#' @export
propagate_phosphorus_measurement_uncertainty <- function(
  multi_param_results,
  stoichiometry_array,
  class_uncertainty,
  class_names = c("J1", "J2", "A1", "A2", "A3")
) {
  SSD_cols <- paste0("SSD_", class_names)

  if (!all(SSD_cols %in% colnames(multi_param_results))) {
    stop(
      "multi_param_results is missing one or more expected SSD columns: ",
      paste(setdiff(SSD_cols, colnames(multi_param_results)), collapse = ", ")
    )
  }
  if (
    nrow(stoichiometry_array) != length(class_names) ||
      nrow(class_uncertainty) != length(class_names)
  ) {
    stop(
      "stoichiometry_array and class_uncertainty must have exactly one row per entry of class_names, in the same order."
    )
  }

  biomass_i <- as.numeric(stoichiometry_array$biomass)
  sem_i <- as.numeric(class_uncertainty$sem_percentP)
  sd_i <- as.numeric(class_uncertainty$sd_percentP)

  # Biomass-weighted contribution of each class to total population biomass,
  # for every simulated parameter combination
  SSD <- as.matrix(multi_param_results[, ..SSD_cols])
  weights <- sweep(SSD, 2, biomass_i, "*") / multi_param_results$mean_biomass

  var_meas_sem <- as.numeric((weights^2) %*% (sem_i^2))
  var_meas_sd <- as.numeric((weights^2) %*% (sd_i^2))

  results <- copy(multi_param_results)
  results[, sd_meas_sem := sqrt(var_meas_sem)]
  results[, sd_meas_sd := sqrt(var_meas_sd)]

  return(results[])
}

#' Monte Carlo draws of population-level %P under resampled class phosphorus
#' content
#'
#' @description
#' Complements \code{propagate_phosphorus_measurement_uncertainty} with
#' explicit Monte Carlo draws of population-level %P under resampled
#' size-class %P values, for use in visualizing the propagated distribution
#' (supplementary figure) rather than only its analytic standard deviation.
#' For each temperature, \code{n_draws} multi-parameter simulations are
#' resampled (with replacement) from \code{multi_param_results}, and for
#' each draw a new %P value per size class is sampled from a normal
#' distribution centered on the measured class mean, with standard
#' deviation given by \code{uncertainty_type}. The resampled class values
#' are combined with the demographic biomass weights of the corresponding
#' simulation to obtain a resampled population-level %P.
#'
#' @param multi_param_results A data.table as described in
#'   \code{propagate_phosphorus_measurement_uncertainty}.
#' @param stoichiometry_array The fixed stoichiometry matrix (see above).
#' @param class_uncertainty A data.table as returned by
#'   \code{calculate_phosphorus_class_uncertainty}.
#' @param class_names Character vector of size class names (default as
#'   above).
#' @param uncertainty_type Which measure of class-level uncertainty to draw
#'   from: \code{"sem"} (uncertainty on the class mean) or \code{"sd"}
#'   (between-replicate variability). Default \code{"sem"}.
#' @param n_draws Number of Monte Carlo draws per temperature. Default
#'   10000.
#' @param seed Random seed for reproducibility. Default 1.
#'
#' @return A data.table with columns \code{theta} and \code{mean_percentP}
#'   (resampled population-level %P), one row per draw and temperature.
#'
#' @export
simulate_phosphorus_uncertainty_distribution <- function(
  multi_param_results,
  stoichiometry_array,
  class_uncertainty,
  class_names = c("J1", "J2", "A1", "A2", "A3"),
  uncertainty_type = c("sem", "sd"),
  n_draws = 10000,
  seed = 1
) {
  uncertainty_type <- match.arg(uncertainty_type)
  set.seed(seed)

  SSD_cols <- paste0("SSD_", class_names)
  biomass_i <- as.numeric(stoichiometry_array$biomass)
  spread_i <- if (uncertainty_type == "sem") {
    as.numeric(class_uncertainty$sem_percentP)
  } else {
    as.numeric(class_uncertainty$sd_percentP)
  }
  mean_i <- as.numeric(class_uncertainty$mean_percentP)

  theta_values <- unique(multi_param_results$theta)
  draws_by_theta <- vector("list", length(theta_values))
  names(draws_by_theta) <- as.character(theta_values)

  for (theta_val in theta_values) {
    sims_theta <- multi_param_results[theta == theta_val]
    draw_idx <- sample.int(nrow(sims_theta), n_draws, replace = TRUE)

    SSD <- as.matrix(sims_theta[draw_idx, ..SSD_cols])
    total_biomass <- sims_theta$mean_biomass[draw_idx]

    # One independent resampled %P value per class per draw
    resampled_P <- vapply(
      seq_along(class_names),
      function(j) rnorm(n_draws, mean = mean_i[j], sd = spread_i[j]),
      numeric(n_draws)
    )

    weighted_biomass <- sweep(SSD, 2, biomass_i, "*")
    percentP_resampled <- rowSums(weighted_biomass * resampled_P) /
      total_biomass

    draws_by_theta[[as.character(theta_val)]] <- data.table(
      theta = theta_val,
      mean_percentP = percentP_resampled
    )
  }

  return(rbindlist(draws_by_theta)[])
}

#' Combine demographic-only and uncertainty-propagated %P distributions
#'
#' @description
#' Assembles a single long-format data table combining the population-level
#' %P values driven by demographic variation alone (the existing
#' \code{multi_param_results}) with the two Monte Carlo distributions
#' obtained after propagating size-class phosphorus measurement uncertainty
#' (standard error of the class mean, and between-replicate standard
#' deviation), for direct comparison and plotting (supplementary figure).
#'
#' @param multi_param_results A data.table with columns \code{theta} and
#'   \code{mean_percentP}, as produced by the multi-parameter simulation.
#' @param uncertainty_draws_sem A data.table as returned by
#'   \code{simulate_phosphorus_uncertainty_distribution} with
#'   \code{uncertainty_type = "sem"}.
#' @param uncertainty_draws_sd A data.table as returned by
#'   \code{simulate_phosphorus_uncertainty_distribution} with
#'   \code{uncertainty_type = "sd"}.
#'
#' @return A data.table with columns \code{theta}, \code{mean_percentP} and
#'   \code{source}, a factor with levels \code{"Demographic variation only"},
#'   \code{"+ measurement uncertainty (SEM)"} and
#'   \code{"+ measurement uncertainty (replicate SD)"}.
#'
#' @export
combine_phosphorus_uncertainty_sources <- function(
  multi_param_results,
  uncertainty_draws_sem,
  uncertainty_draws_sd
) {
  source_levels <- c(
    "Demographic variation only",
    "Demographic variation and measurement uncertainty (SEM)",
    "Demographic variation and measurement uncertainty (replicate SD)"
  )

  demographic_only <- multi_param_results[,
    .(theta, mean_percentP, source = source_levels[1])
  ]
  with_sem <- uncertainty_draws_sem[, .(
    theta,
    mean_percentP,
    source = source_levels[2]
  )]
  with_sd <- uncertainty_draws_sd[, .(
    theta,
    mean_percentP,
    source = source_levels[3]
  )]

  combined <- rbindlist(list(demographic_only, with_sem, with_sd))
  combined[, source := factor(source, levels = source_levels)]

  return(combined[])
}

#' Summarize propagated phosphorus uncertainty by temperature
#'
#' @description
#' Computes, for each simulated temperature, the standard deviation of
#' population-level %P attributable to demographic variation alone, and the
#' mean standard deviation attributable to size-class phosphorus measurement
#' uncertainty (both the standard-error-based and the between-replicate
#' standard-deviation-based estimates), for direct quantitative comparison
#' and citation in the manuscript text.
#'
#' @param multi_param_results_with_uncertainty A data.table as returned by
#'   \code{propagate_phosphorus_measurement_uncertainty}, containing
#'   \code{theta}, \code{mean_percentP}, \code{sd_meas_sem} and
#'   \code{sd_meas_sd}.
#'
#' @return A data.table with one row per temperature and columns
#'   \code{theta}, \code{sd_demographic} (standard deviation of
#'   \code{mean_percentP} across simulations), \code{mean_sd_meas_sem} and
#'   \code{mean_sd_meas_sd} (average propagated measurement-uncertainty
#'   standard deviation).
#'
#' @export
summarize_phosphorus_uncertainty <- function(
  multi_param_results_with_uncertainty
) {
  summary_table <- multi_param_results_with_uncertainty[,
    .(
      sd_demographic = sd(mean_percentP, na.rm = TRUE),
      mean_sd_meas_sem = mean(sd_meas_sem, na.rm = TRUE),
      mean_sd_meas_sd = mean(sd_meas_sd, na.rm = TRUE)
    ),
    by = theta
  ]
  setorder(summary_table, theta)

  return(summary_table[])
}
