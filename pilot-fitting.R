

#### Installing necessary packages if they are not already installed ####

required_packages <- c(
  "bayesplot", "cmdstanr", "dplyr", "ggplot2", "posterior", "tidyr"
)
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop(
    "Install the following packages before running this script: ",
    paste(missing_packages, collapse = ", ")
  )
}

library(cmdstanr) # install from repo 'https://stan-dev.r-universe.dev'
library(dplyr)
library(ggplot2)
library(posterior)
library(tidyr)
library(bayesplot)

#### Setting up paths and directories #####

  data_path <- "cleaned_anon_pilot_data.csv" # path to data file with responses and RTs
  stan_path <- "SA_model.stan" # path to Stan model file (adapted from Kang et al., 2023)
  output_dir <- "single-accumulator-fits" # output directory for saving results
  cmdstan_output_dir <- file.path(output_dir, "cmdstan") # output directory for CmdStan intermediate files
  if (!dir.exists(cmdstan_output_dir) &&
      !dir.create(cmdstan_output_dir, recursive = TRUE, showWarnings = FALSE)) {
    stop("Could not create CmdStan output directory: ", cmdstan_output_dir, call. = FALSE)
  }

### Set up CmdStan path and check if CmdStan is installed

  tryCatch(
    cmdstan_path <- cmdstanr::cmdstan_path(),
    error = function(e) {
      stop(
        "CmdStan is not configured for this R session. ",
        "Install it with cmdstanr::install_cmdstan(), or set CMDSTAN ",
        "to the CmdStan installation directory.",
        call. = FALSE
      )
    }
  )

#### Preparing data for Stan model #####

# Define a function to categorize items into conditions

  item_condition <- function(item) {
    ifelse(grepl("^SWLS", item), "general", "domain")
  }

# Prepare to reshape the data from wide to long format.

  response_columns <- grep(
    "_response_value$",
    names(read.csv(data_path, nrows = 1)),
    value = TRUE
  )
  rt_columns <- sub("_response_value$", "_rt", response_columns)

# Reshape the data to long format, filter data, and categorize items

  pilot_long <- read.csv(data_path, stringsAsFactors = FALSE) %>%
    select(ID, all_of(response_columns), all_of(rt_columns)) %>%
    pivot_longer(
      -ID,
      names_to = c("item", ".value"),
      names_pattern = "^(.*)_(response_value|rt)$"
    ) %>%
    transmute(
      ID = as.character(ID), # participant ID as character
      item = as.character(item), # item name as character
      resp = as.integer(response_value), # response value as integer
      rt = as.numeric(rt) / 1000, # changes milliseconds to seconds
      condition = item_condition(item) # assigns condition based on item prefix
    ) %>%
    filter(
      !grepl("^attention_check", item), # filter out attention check items
      !grepl("^practice", item), # filter out practice items
      !is.na(resp), # filter out rows with missing responses due to item being non-applicable (N = 81)
      !is.na(rt), # filter out rows with missing RTs due to item being non-applicable (N = 81)
    )

# Function to prepare long-format data for Stan model

  make_stan_data <- function(data) { 
    items <- sort(unique(data$item))
    participants <- sort(unique(data$ID))
    indexed <- data %>%
      mutate(
        condition_index = ifelse(condition == "general", 1L, 2L),
        item_index = match(item, items)
      )
    participant_index <- match(indexed$ID, participants)
    min_rt_by_participant <- vapply(
      seq_along(participants),
      function(p) min(indexed$rt[participant_index == p]),
      numeric(1)
    )
    list(
      N = nrow(indexed),
      I = length(items),
      P = length(participants),
      condition = indexed$condition_index,
      item = indexed$item_index,
      participant = participant_index,
      resp = indexed$resp,
      rt = indexed$rt,
      minRT = min_rt_by_participant
    )
  }

### Fitting the Stan model ####

  model <- cmdstan_model(stan_path) # call to compile the Stan model
  stan_data <- make_stan_data(pilot_long) # transform data for Stan model

# Prior-predictive checks (check if the priors are reasonable by simulating data from the prior distributions)
# If they produce distributions that do not include the pilot data, adjust the priors. 

  run_prior_predictive_check <- TRUE # set to FALSE to skip prior-predictive checks
  prior_predictive_draws <- 200L # 200 data sets to simulate from the prior distributions

  # Helper functions for prior-predictive checks
  if (run_prior_predictive_check) {
    # Keep these draws synchronized with the priors in SA_model.stan.
    draw_lkj_cholesky <- function(K, eta) {
      L <- diag(K)
      for (i in 2:K) {
        product <- 1
        for (j in seq_len(i - 1L)) {
          shape <- eta + (K - j - 1) / 2
          partial_correlation <- 2 * rbeta(1, shape, shape) - 1
          L[i, j] <- partial_correlation * product
          product <- product * sqrt(1 - partial_correlation^2)
        }
        L[i, i] <- product
      }
      L
    }

    draw_inverse_gaussian <- function(mu, lambda) {
      if (anyNA(mu) || anyNA(lambda) || any(mu < 0) || any(lambda < 0)) {
        stop("Invalid inverse-Gaussian parameters in prior-predictive draw.", call. = FALSE)
      }

      draws <- rep(NA_real_, length(mu))
      zero_boundary <- lambda == 0 & mu == 0
      infinite_mean <- is.infinite(mu)
      draws[zero_boundary] <- 0
      draws[infinite_mean] <- Inf

      valid <- !(zero_boundary | infinite_mean)
      if (any(valid)) {
        mu_valid <- mu[valid]
        lambda_valid <- lambda[valid]
        v <- rnorm(length(mu_valid))^2
        q <- (mu_valid / lambda_valid) * v

        x <- numeric(length(mu_valid))
        large_q <- q > 1e150
        x[large_q] <- lambda_valid[large_q] / v[large_q]
        x[!large_q] <- mu_valid[!large_q] / (
          1 + q[!large_q] / 2 +
            sqrt(q[!large_q] + (q[!large_q] / 2)^2)
        )

        choose_x <- runif(length(mu_valid)) <= 1 / (1 + x / mu_valid)
        draws_valid <- x
        use_reciprocal <- !choose_x
        draws_valid[use_reciprocal] <- exp(
          2 * log(mu_valid[use_reciprocal]) - log(x[use_reciprocal])
        )
        draws[valid] <- draws_valid
      }

      draws
    }

    draw_prior_parameters <- function(draw_id, data) {
      P <- data$P
      I <- data$I
      N <- data$N

      theta_condition <- rnorm(2, 0, 0.5)
      log_gamma_condition <- rnorm(2, 0, 0.5)
      omega_sd <- abs(rnorm(4, mean = 0, sd = 0.5))
      L_R_participant <- draw_lkj_cholesky(4, eta = 1)
      z_participant <- matrix(rnorm(P * 4), nrow = P, ncol = 4)
      participant_effect <- z_participant %*%
        t(L_R_participant) %*% diag(omega_sd)

      theta_participant <- sweep(
        participant_effect[, 1:2, drop = FALSE],
        2,
        theta_condition,
        "+"
      )
      log_gamma_participant <- sweep(
        participant_effect[, 3:4, drop = FALSE],
        2,
        log_gamma_condition,
        "+"
      )
      gamma_participant <- exp(log_gamma_participant)

      a <- rep(1, I)
      b <- rnorm(I, 0, 0.5)
      # sc <- runif(1, 0, 5) # temporarily disabled; fixed at 1
      tau <- sort(runif(4, -5, 5))
      t0_rel <- runif(P, 0, 1)

      theta <- theta_participant[cbind(data$participant, data$condition)]
      gamma <- gamma_participant[cbind(data$participant, data$condition)]
      alpha <- gamma / a[data$item]
      nu <- theta - b[data$item]
      eta <- alpha * nu
      bdd <- alpha
      nu_abs <- abs(nu)
      t0 <- 0.350 + (data$minRT - 0.350) * t0_rel
      t0_trial <- t0[data$participant]

      list(
        draw = draw_id,
        tau = tau,
        eta = eta,
        bdd = bdd,
        nu_abs = nu_abs,
        t0_trial = t0_trial,
        parameter_values = bind_rows(
          data.frame(
            draw = draw_id,
            parameter = "a_i",
            index = seq_len(I),
            value = a
          ),
          data.frame(
            draw = draw_id,
            parameter = "alpha_n",
            index = seq_len(N),
            value = alpha
          ),
          data.frame(
            draw = draw_id,
            parameter = "bdd_n",
            index = seq_len(N),
            value = bdd
          ),
          data.frame(
            draw = draw_id,
            parameter = "nu_n",
            index = seq_len(N),
            value = nu
          ),
          data.frame(
            draw = draw_id,
            parameter = "|nu_n|",
            index = seq_len(N),
            value = nu_abs
          ),
          data.frame(
            draw = draw_id,
            parameter = "bdd/|nu_n|",
            index = seq_len(N),
            value = bdd / nu_abs
          ),
          data.frame(
            draw = draw_id,
            parameter = "t0",
            index = seq_len(P),
            value = t0
          )
        )
      )
    }

    simulate_prior_dataset <- function(prior_parameters, data) {
      N <- data$N
      cumulative_prob <- vapply(
        prior_parameters$tau,
        function(cutpoint) pnorm(cutpoint - prior_parameters$eta),
        numeric(N)
      )
      response_prob <- cbind(
        cumulative_prob[, 1],
        cumulative_prob[, 2:4, drop = FALSE] -
          cumulative_prob[, 1:3, drop = FALSE],
        1 - cumulative_prob[, 4]
      )
      response_prob <- pmax(response_prob, 1e-100)
      response_prob <- response_prob / rowSums(response_prob)
      cumulative_response_prob <- t(apply(response_prob, 1, cumsum))
      response <- 1L + rowSums(sweep(
        cumulative_response_prob[, 1:4, drop = FALSE],
        1,
        runif(N),
        function(cumulative, draw) draw > cumulative
      ))

      decision_time <- draw_inverse_gaussian(
        mu = prior_parameters$bdd / prior_parameters$nu_abs,
        lambda = prior_parameters$bdd^2
      )

      data.frame(
        draw = prior_parameters$draw,
        condition = factor(
          c("general", "domain")[data$condition],
          levels = c("general", "domain")
        ),
        response = response,
        rt = prior_parameters$t0_trial + decision_time,
        bdd = prior_parameters$bdd,
        abs_nu = prior_parameters$nu_abs
      )
    }

    # Simulate prior-predictive datasets (set seed for reproducibilitity)
    set.seed(20261130)
    prior_parameter_draws <- lapply(
      seq_len(prior_predictive_draws),
      draw_prior_parameters,
      data = stan_data
    )
    prior_parameter_values <- bind_rows(lapply(
      prior_parameter_draws,
      `[[`,
      "parameter_values"
    ))
    nu_abs_draws <- prior_parameter_values$value[
      prior_parameter_values$parameter == "|nu_n|"
    ]
    bdd_draws <- prior_parameter_values$value[
      prior_parameter_values$parameter == "bdd_n"
    ]
    bdd_over_nu_draws <- prior_parameter_values$value[
      prior_parameter_values$parameter == "bdd/|nu_n|"
    ]
    prior_parameter_diagnostics <- data.frame(
      Diagnostic = c(
        "|nu_n| < 0.05",
        "|nu_n| < 0.10",
        "|nu_n| > 5",
        "bdd_n > 10",
        "bdd_n/|nu_n| > 10",
        "bdd_n/|nu_n| > 30"
      ),
      N = c(
        sum(nu_abs_draws < 0.05),
        sum(nu_abs_draws < 0.10),
        sum(nu_abs_draws > 5.00),
        sum(bdd_draws > 10),
        sum(bdd_over_nu_draws > 10),
        sum(bdd_over_nu_draws > 30)
      ),
      Total = length(nu_abs_draws)
    ) %>%
      mutate(Proportion = N / Total)
    print(prior_parameter_diagnostics)
    write.csv(
      prior_parameter_diagnostics,
      file.path(output_dir, "prior-parameter-diagnostics.csv"),
      row.names = FALSE
    )

    prior_parameter_summary <- prior_parameter_values %>%
      group_by(parameter) %>%
      summarise(
        N = n(),
        Mean = mean(value),
        SD = sd(value),
        Median = median(value),
        `2.5%` = quantile(value, 0.025),
        `25%` = quantile(value, 0.25),
        `75%` = quantile(value, 0.75),
        `97.5%` = quantile(value, 0.975),
        .groups = "drop"
      )
    print(prior_parameter_summary)
    write.csv(
      prior_parameter_summary,
      file.path(output_dir, "prior-parameter-summary.csv"),
      row.names = FALSE
    )
    prior_parameter_plot <- ggplot(
      prior_parameter_values,
      aes(x = value)
    ) +
      geom_density(
        data = filter(prior_parameter_values, parameter != "a_i"),
        fill = "#0072B2",
        alpha = 0.25,
        linewidth = 0.7
      ) +
      geom_vline(
        data = prior_parameter_values %>%
          filter(parameter == "a_i") %>%
          distinct(parameter, value),
        aes(xintercept = value),
        inherit.aes = FALSE,
        colour = "#0072B2",
        linewidth = 0.8
      ) +
      facet_wrap(~ parameter, scales = "free", ncol = 2) +
      labs(
        title = "Prior distributions of model parameters",
        subtitle = paste(
          "Pooled across",
          prior_predictive_draws,
          "parameter draws"
        ),
        x = "Parameter value",
        y = "Density"
      ) +
      theme_minimal()
    ggsave(
      file.path(output_dir, "prior-parameter-distributions.png"),
      prior_parameter_plot,
      width = 10,
      height = 8,
      dpi = 300
    )

    prior_predictive <- bind_rows(lapply(
      prior_parameter_draws,
      simulate_prior_dataset,
      data = stan_data
    ))

    quantile_value <- function(x, probability, na.rm = FALSE) {
      if (na.rm) {
        x <- x[!is.na(x)]
      }
      if (length(x) == 0L) {
        return(NA_real_)
      }
      unname(quantile(x, probability, na.rm = na.rm))
    }

    summarise_rt_distribution <- function(data) {
      rt <- data$rt
      centered_rt <- rt - mean(rt)
      data.frame(
        N = length(rt),
        Mean = mean(rt),
        Median = median(rt),
        SD = sd(rt),
        Skewness = mean(centered_rt^3) / mean(centered_rt^2)^(3 / 2),
        `2.5%` = quantile_value(rt, 0.025),
        `25%` = quantile_value(rt, 0.25),
        `50%` = quantile_value(rt, 0.50),
        `75%` = quantile_value(rt, 0.75),
        `97.5%` = quantile_value(rt, 0.975),
        check.names = FALSE
      )
    }

    prior_rt_by_condition <- prior_predictive %>%
      mutate(
        condition = if_else(
          as.character(condition) == "general",
          "General",
          "Domain"
        )
      ) %>%
      group_by(draw, condition) %>%
      group_modify(~ summarise_rt_distribution(.x)) %>%
      ungroup()
    prior_rt_summary <- prior_rt_by_condition %>%
      mutate(
        condition = factor(
          condition,
          levels = c("Domain", "General")
        )
      )

    observed_rt_by_condition <- pilot_long %>%
      mutate(
        condition = if_else(
          condition == "general",
          "General",
          "Domain"
        )
      ) %>%
      group_by(condition) %>%
      group_modify(~ summarise_rt_distribution(.x)) %>%
      ungroup()
    observed_rt_summary <- observed_rt_by_condition %>%
      mutate(
        condition = factor(
          condition,
          levels = c("Domain", "General")
        )
      )

    rt_check_columns <- c(
      "N", "Mean", "Median", "SD", "Skewness",
      "2.5%", "25%", "50%", "75%", "97.5%"
    )
    prior_rt_check <- prior_rt_summary %>%
      pivot_longer(
        cols = all_of(rt_check_columns),
        names_to = "statistic",
        values_to = "estimate"
      ) %>%
      group_by(condition, statistic) %>%
      summarise(
        prior_p10 = quantile_value(estimate, 0.10, na.rm = TRUE),
        prior_median = quantile_value(estimate, 0.50, na.rm = TRUE),
        prior_p90 = quantile_value(estimate, 0.90, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      left_join(
        observed_rt_summary %>%
          pivot_longer(
            cols = all_of(rt_check_columns),
            names_to = "statistic",
            values_to = "observed"
          ),
        by = c("condition", "statistic")
      )

    print(prior_rt_check) # prior-predictive checks for RT descriptives
    print(observed_rt_summary) # observed pilot data
    write.csv(
      prior_rt_check,
      file.path(output_dir, "prior-predictive-rt-summary.csv"),
      row.names = FALSE
    )

    prior_rt_density_data <- bind_rows(
      prior_predictive %>%
        transmute(
          condition = if_else(
            as.character(condition) == "general",
            "General",
            "Domain"
          ),
          rt,
          source = "Prior predictive"
        ),
      pilot_long %>%
        transmute(
          condition = if_else(condition == "general", "General", "Domain"),
          rt,
          source = "Observed"
        )
    ) %>%
      mutate(
        log_rt = log(rt),
        condition = factor(condition, levels = c("Domain", "General")),
        source = factor(source, levels = c("Prior predictive", "Observed"))
      )

    prior_rt_plot <- ggplot(
      prior_rt_density_data,
      aes(x = log_rt, colour = source, fill = source)
    ) +
      geom_density(alpha = 0.15, linewidth = 0.8) +
      scale_colour_manual(
        values = c("Prior predictive" = "#0072B2", "Observed" = "#D55E00")
      ) +
      scale_fill_manual(
        values = c("Prior predictive" = "#0072B2", "Observed" = "#D55E00")
      ) +
      facet_wrap(~ condition, scales = "free_y") +
      labs(
        title = "Prior-predictive and observed reaction-time distributions",
        subtitle = "Prior-predictive RTs pooled across simulated datasets",
        x = "Log RT (seconds)",
        y = "Density",
        colour = NULL,
        fill = NULL
      ) +
      theme_minimal()

    prior_response_props <- prior_predictive %>%
      count(draw, condition, response, name = "n") %>%
      tidyr::complete(
        draw,
        condition,
        response = 1:5,
        fill = list(n = 0)
      ) %>%
      group_by(draw, condition) %>%
      mutate(proportion = n / sum(n)) %>%
      ungroup()

    observed_response_props <- pilot_long %>%
      transmute(
        condition = factor(condition, levels = c("general", "domain")),
        response = resp
      ) %>%
      count(condition, response, name = "n") %>%
      tidyr::complete(
        condition,
        response = 1:5,
        fill = list(n = 0)
      ) %>%
      group_by(condition) %>%
      mutate(proportion = n / sum(n)) %>%
      ungroup()

    prior_response_check <- prior_response_props %>%
      group_by(condition, response) %>%
      summarise(
        p10 = quantile(proportion, 0.10),
        median = median(proportion),
        p90 = quantile(proportion, 0.90),
        .groups = "drop"
      ) %>%
      left_join(
        observed_response_props %>%
          select(condition, response, observed_proportion = proportion),
        by = c("condition", "response")
      )

    print(prior_response_check)
    write.csv(
      prior_response_check,
      file.path(output_dir, "prior-predictive-response-summary.csv"),
      row.names = FALSE
    )

    prior_response_plot <- ggplot(
      prior_response_props,
      aes(x = factor(response), y = proportion)
    ) +
      geom_boxplot(outlier.alpha = 0.15) +
      geom_point(
        data = observed_response_props,
        aes(x = factor(response), y = proportion),
        colour = "red",
        size = 2
      ) +
      facet_wrap(~ condition) +
      labs(
        title = "Prior-predictive response proportions",
        subtitle = "Red points show observed data; boxes show simulated datasets",
        x = "Response category",
        y = "Proportion"
      ) +
      theme_minimal()

    prior_rt_category_data <- prior_predictive %>%
      mutate(
        rt_category = case_when(
          rt < 1 ~ "Under 1 second",
          rt <= 13.8 ~ "1 to 13.8 seconds",
          rt > 13.8 ~ "Above 13.8 seconds"
        ),
        rt_category = factor(
          rt_category,
          levels = c(
            "Under 1 second",
            "1 to 13.8 seconds",
            "Above 13.8 seconds"
          )
        )
      )
    prior_bdd_drift_plot <- ggplot(
      prior_rt_category_data,
      aes(x = abs_nu, y = bdd, colour = rt_category)
    ) +
      geom_point(alpha = 0.25, size = 0.7) +
      scale_x_log10() +
      scale_y_log10() +
      scale_colour_manual(
        values = c(
          "Under 1 second" = "#0072B2",
          "1 to 13.8 seconds" = "#E69F00",
          "Above 13.8 seconds" = "#D55E00"
        )
      ) +
      labs(
        title = "Prior-predictive decision boundary and absolute drift",
        subtitle = "Both axes use a log10 scale",
        x = "Absolute drift rate (|nu|)",
        y = "Decision boundary (bdd)",
        colour = "Simulated RT"
      ) +
      theme_minimal()

    ggsave(
      file.path(output_dir, "prior-predictive-rt.png"),
      prior_rt_plot,
      width = 10,
      height = 5,
      dpi = 300
    )
    ggsave(
      file.path(output_dir, "prior-predictive-responses.png"),
      prior_response_plot,
      width = 10,
      height = 5,
      dpi = 300
    )
    ggsave(
      file.path(output_dir, "prior-predictive-bdd-vs-abs-nu.png"),
      prior_bdd_drift_plot,
      width = 8,
      height = 6,
      dpi = 300
    )
  }

# Once the prior-predictive checks are satisfactory (are capable of representing macro patterns in the pilot data), fit the model to the observed data.

  joint_fit <- model$sample( # running Stan's default MCMC algorithm
      data = stan_data,
      seed = 20261116,
      chains = 4, # default
      parallel_chains = 4, # default
      iter_warmup = 1000, # discarded warmup iterations
      iter_sampling = 1000, # more can increase precision of estimates
      adapt_delta = 0.95, # increase from 0.8 default to reduce divergent transitions
      max_treedepth = 12, # increase from 10 default to reduce divergent transitions
      output_dir = cmdstan_output_dir,
      refresh = 500 # print progress every 500 iterations
    )

# Save fit results and posterior draws to RDS files 
saveRDS(
  joint_fit,
  file.path(output_dir, "single-accumulator-joint-fit.rds")
)

saveRDS(
  as_draws_df(joint_fit$draws()),
  file.path(output_dir, "single-accumulator-joint-draws.rds")
)

# Load the saved fit and draws into the workspace.
joint_fit <- readRDS(file.path(output_dir, "single-accumulator-joint-fit.rds"))
joint_draws <- readRDS(file.path(output_dir, "single-accumulator-joint-draws.rds"))

### Diagnostic checks and summaries of the fitted model

# Check diagnostic warning and summaries

joint_fit$diagnostic_summary() # divergent transitions, max treedepth, and E-BFMI < 0.3)

# Trace plots (to see which parameters are not mixing well)

t0_diagnostic_indices <- unique(round(seq(
  from = 1,
  to = stan_data$P,
  length.out = min(5L, stan_data$P)
)))

trace_plot_parameters <- c( # parameters to include in trace plots
  paste0("t0_rel[", t0_diagnostic_indices, "]"),
  paste0("tau[", 1:4, "]"),
  paste0("theta_condition[", 1:2, "]"),
  paste0("gamma_condition[", 1:2, "]"),
  paste0("omega_sd[", 1:4, "]")
)

trace_plot <- bayesplot::mcmc_trace( # trace plots for selected parameters
  joint_fit$draws(
    variables = trace_plot_parameters,
    format = "draws_array"
  ),
  pars = trace_plot_parameters,
  np = bayesplot::nuts_params(joint_fit),
  np_style = bayesplot::trace_style_np(),
  facet_args = list(ncol = 2)
)

# Summarize to population-level parameters and save to CSV files
posterior_summaries <- joint_fit$summary() # check rhat and ESS bulk for diagnostics

population_parameters <- c(
  "theta_condition", # drift rate per condition
  "gamma_condition", # threshold per condition
  "omega_sd", # participant-specific standard deviations
  "t0", # participant-specific non-decision time
  "tau" # thresholds
)

# Label condition- and participant-level parameters in the summary table
population_posterior_summaries <- joint_fit$summary(
  variables = population_parameters
) %>%
  mutate(
    condition = case_when(
      grepl("^t0\\[", variable) ~ "Participant",
      grepl("^omega_sd\\[(1|3)\\]$", variable) ~ "General",
      grepl("^omega_sd\\[(2|4)\\]$", variable) ~ "Domain",
      grepl("\\[(1)\\]", variable) ~ "General",
      grepl("\\[(2)\\]", variable) ~ "Domain",
      TRUE ~ "Shared"
    ),
    .before = 1
  )

write.csv(
  population_posterior_summaries,
  file.path(output_dir, "population-posterior-summaries.csv"),
  row.names = FALSE
)

write.csv(
  posterior_summaries,
  file.path(output_dir, "posterior-summaries.csv"),
  row.names = FALSE
)

# Setting up parameters to plot posterior distributions for
plot_parameters <- c(
  "theta_condition", # drift rate
  "gamma_condition", # treshold
  "tau[1]", # first threshold
  "tau[2]", # second threshold
  "tau[3]", # third threshold
  "tau[4]", # fourth threshold
  "omega_sd[1]", # theta SD, general condition
  "omega_sd[2]", # theta SD, domain condition
  "omega_sd[3]", # log-gamma SD, general condition
  "omega_sd[4]" # log-gamma SD, domain condition
)

# Preparing posterior draws for plotting
posterior_draws <- as_draws_df(
  joint_fit$draws(variables = plot_parameters)
) %>%
  select(-.chain, -.iteration, -.draw) %>%
  pivot_longer(everything(), names_to = "parameter", values_to = "value") %>%
  mutate(
    parameter = case_when(
      parameter == "omega_sd[1]" ~ "omega_sd[theta,general]",
      parameter == "omega_sd[2]" ~ "omega_sd[theta,domain]",
      parameter == "omega_sd[3]" ~ "omega_sd[log_gamma,general]",
      parameter == "omega_sd[4]" ~ "omega_sd[log_gamma,domain]",
      TRUE ~ parameter
    ),
    condition = case_when(
      grepl("^tau|^omega_sd", parameter) ~ "shared",
      grepl("\\[1\\]", parameter) ~ "general",
      grepl("\\[2\\]", parameter) ~ "domain",
      TRUE ~ "shared"
    )
  )

# Plotting posterior distributions for the selected parameters
posterior_plot <- ggplot(
  posterior_draws,
  aes(x = value, fill = condition, color = condition)
) +
  geom_density(alpha = 0.25, linewidth = 0.7) +
  facet_wrap(~parameter, scales = "free", ncol = 2) +
  labs(
    title = "Single-accumulator posterior distributions",
    x = "Parameter value",
    y = "Density",
    fill = "Condition",
    color = "Condition"
  ) +
  theme_minimal(base_size = 10)

ggsave(
  file.path(output_dir, "posterior-distributions.png"),
  posterior_plot,
  width = 8,
  height = 10,
  dpi = 300
)

participant_t0_summaries <- joint_fit$summary(
  variables = "t0"
) %>%
  mutate(
    participant = as.integer(sub(".*\\[(\\d+)\\]$", "\\1", variable))
  )

participant_t0_plot <- ggplot(
  participant_t0_summaries,
  aes(y = participant, x = median)
) +
  geom_segment(
    aes(x = q5, xend = q95, yend = participant),
    linewidth = 0.5
  ) +
  geom_point(size = 1.5) +
  scale_y_reverse(
    breaks = seq(1, nrow(participant_t0_summaries), by = 5)
  ) +
  labs(
    title = "Participant non-decision times",
    x = "Non-decision time (seconds)",
    y = "Participant index"
  ) +
  theme_minimal(base_size = 10)

ggsave(
  file.path(output_dir, "participant-nondecision-times.png"),
  participant_t0_plot,
  width = 8,
  height = 10,
  dpi = 300
)
