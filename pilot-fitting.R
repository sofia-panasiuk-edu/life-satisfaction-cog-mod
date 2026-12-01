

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

  data_path <- "cleaned_pilot_data.csv" # path to data file with responses and RTs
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

# Create a tibble with item names and their corresponding text descriptions
# to calculate word length for use as a model covariate.
  item_text <- tibble(
    item = c(
      "SWLS1_OVERALL", "SWLS1_RIGHT_NOW", "SWLS2_OVERALL", "SWLS2_RIGHT_NOW",
      "SWLS3_OVERALL", "SWLS3_RIGHT_NOW", "SWLS4_OVERALL", "SWLS4_THIS_YEAR",
      "SWLS5_OVERALL", "SWLS5_THIS_YEAR", "MSLSS19", "MSLSS7", "CSLSS20",
      "CSLSS23", "CSLSS5", "CSLSS48", "CSLSS55", "CSLSS72", "MSLSS40",
      "CSLSS86N", "CSLSS81N", "LISAT7", "LISAT6", "LISAT5"
    ),
    text = c(
      "In most ways, my life is close to my ideal",
      "In most ways, my life right now is close to my ideal",
      "The conditions of my life are excellent",
      "The conditions of my life right now are excellent",
      "I am satisfied with my life",
      "I am satisfied with my life right now",
      "So far, I have gotten the important things I want in life",
      "So far this year, I have gotten the important things I want in life",
      "If I could live my life over, I would change almost nothing",
      "If I could live this year over, I would change almost nothing",
      "My family gets along well together",
      "I like spending time with my family",
      "My friends make my student life more bearable",
      "My friends at school genuinely care about me",
      "My professors are considerate of my circumstances",
      "The quality of education I receive corresponds to the tuition I pay",
      "I make those around me proud by achieving high grades",
      "My efforts pay off whenever I get good grades",
      "I like where I live",
      "I rarely find time for other things because of my coursework",
      "I feel guilty resting because of my academic responsibilities",
      "I feel satisfied with my romantic or dating life",
      "I feel satisfied with my sexual life",
      "I feel satisfied with my financial situation"
    )
  ) %>%
    mutate(word_length = lengths(regmatches(text, gregexpr("\\S+", text))))

  # Prepares for re-shaping the data from wide to long format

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
    ) %>%
    left_join(
      item_text %>% select(item, word_length),
      by = "item"
    )

# Standardize word length for use as a model covariate

  item_word_lengths <- pilot_long %>% distinct(item, word_length)
  word_length_mean <- mean(item_word_lengths$word_length)
  word_length_sd <- sd(item_word_lengths$word_length)
  if (!is.finite(word_length_sd) || word_length_sd == 0) {
    stop("Word length must vary across items to use it as a covariate.", call. = FALSE)
  }
  pilot_long <- pilot_long %>%
    mutate(word_length_z = (word_length - word_length_mean) / word_length_sd)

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
      word_length = indexed$word_length_z,
      minRT = min_rt_by_participant,
      a_constraint = length(items)
    )
  }

### Fitting the Stan model ####

  model <- cmdstan_model(stan_path) # call to compile the Stan model
  stan_data <- make_stan_data(pilot_long) # transform data for Stan model

# Prior-predictive checks (check if the priors are reasonable by simulating data from the prior distributions)
# If they produce distributions that do not include the pilot data, adjust the priors. 

  run_prior_predictive_check <- TRUE # set to FALSE to skip prior-predictive checks
  prior_predictive_draws <- 200L # 200 data sets to simulate from the prior distributions

  if (run_prior_predictive_check) {
    # Keep these draws synchronized with the priors in SA_Kang_etal_joint.stan.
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

    simulate_prior_dataset <- function(draw_id, data) {
      P <- data$P
      I <- data$I
      N <- data$N

      theta_condition <- rnorm(2, 0, 1)
      log_gamma_condition <- rnorm(2, 0, 1)
      omega_sd <- abs(rnorm(2, mean = 0, sd = 1))
      sigma_participant <- c(
        rep(omega_sd[2], 2),
        rep(omega_sd[1], 2)
      )
      L_R_participant <- draw_lkj_cholesky(4, eta = 1)
      z_participant <- matrix(rnorm(P * 4), nrow = P, ncol = 4)
      participant_effect <- z_participant %*%
        t(L_R_participant) %*%
        diag(sigma_participant)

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

      a <- numeric(I)
      a[I] <- 1
      a[seq_len(I - 1L)] <- exp(rnorm(I - 1L, 0, 0.5))
      b <- rnorm(I, 0, 1)
      sc <- runif(1, 0, 10)
      tau <- sort(runif(4, -5, 5))
      t0_rel <- runif(P, 0, 1)
      beta_t0_word_length <- rnorm(1, 0, 1)

      theta <- theta_participant[cbind(data$participant, data$condition)]
      gamma <- gamma_participant[cbind(data$participant, data$condition)]
      alpha <- gamma / a[data$item]
      nu <- theta - b[data$item]
      eta <- alpha * nu

      cumulative_prob <- vapply(
        tau,
        function(cutpoint) pnorm(cutpoint - eta),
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

      t0_trial <- data$minRT[data$participant] * plogis(
        qlogis(t0_rel[data$participant]) +
          beta_t0_word_length * data$word_length
      )
      boundary <- sc * alpha
      drift <- abs(nu)
      decision_time <- draw_inverse_gaussian(
        mu = boundary / drift,
        lambda = boundary^2
      )

      data.frame(
        draw = draw_id,
        condition = factor(
          c("general", "domain")[data$condition],
          levels = c("general", "domain")
        ),
        response = response,
        rt = t0_trial + decision_time
      )
    }

    set.seed(20261130)
    prior_predictive <- bind_rows(lapply(
      seq_len(prior_predictive_draws),
      simulate_prior_dataset,
      data = stan_data
    ))

    quantile_finite <- function(x, probability) {
      x <- x[is.finite(x)]
      if (length(x) == 0) {
        return(NA_real_)
      }
      unname(quantile(x, probability))
    }

    prior_rt_summary <- prior_predictive %>%
      group_by(draw, condition) %>%
      summarise(
        q50 = quantile_finite(rt, 0.50),
        q95 = quantile_finite(rt, 0.95),
        q99 = quantile_finite(rt, 0.99),
        p_over_10_seconds = mean(rt > 10),
        p_over_20_seconds = mean(rt > 20),
        p_nonfinite = mean(!is.finite(rt)),
        .groups = "drop"
      )

    observed_rt_summary <- pilot_long %>%
      mutate(
        condition = factor(condition, levels = c("general", "domain"))
      ) %>%
      group_by(condition) %>%
      summarise(
        q50 = quantile(rt, 0.50),
        q95 = quantile(rt, 0.95),
        q99 = quantile(rt, 0.99),
        p_over_10_seconds = mean(rt > 10),
        p_over_20_seconds = mean(rt > 20),
        p_nonfinite = 0,
        .groups = "drop"
      )

    prior_rt_check <- prior_rt_summary %>%
      group_by(condition) %>%
      summarise(
        across(
          c(q50, q95, q99, p_over_10_seconds, p_over_20_seconds, p_nonfinite),
          list(
            p10 = ~ quantile(.x, 0.10, na.rm = TRUE),
            median = ~ median(.x, na.rm = TRUE),
            p90 = ~ quantile(.x, 0.90, na.rm = TRUE)
          )
        ),
        .groups = "drop"
      )

    prior_joint_summary <- prior_predictive %>%
      group_by(draw, condition) %>%
      summarise(
        neutral_response_rate = mean(response == 3L),
        neutral_rt_under_10_proportion = if (any(response == 3L)) {
          mean(rt[response == 3L] < 10)
        } else {
          NA_real_
        },
        neutral_rt_q90 = quantile_finite(rt[response == 3L], 0.90),
        neutral_rt_q95 = quantile_finite(rt[response == 3L], 0.95),
        .groups = "drop"
      )

    observed_joint_summary <- pilot_long %>%
      mutate(
        condition = factor(condition, levels = c("general", "domain"))
      ) %>%
      group_by(condition) %>%
      summarise(
        neutral_response_rate = mean(resp == 3L),
        neutral_rt_under_10_proportion = if (any(resp == 3L)) {
          mean(rt[resp == 3L] < 10)
        } else {
          NA_real_
        },
        neutral_rt_q90 = quantile_finite(rt[resp == 3L], 0.90),
        neutral_rt_q95 = quantile_finite(rt[resp == 3L], 0.95),
        .groups = "drop"
      )

    prior_joint_check <- prior_joint_summary %>%
      group_by(condition) %>%
      summarise(
        across(
          c(
            neutral_response_rate,
            neutral_rt_under_10_proportion,
            neutral_rt_q90,
            neutral_rt_q95
          ),
          list(
            p10 = ~ quantile_finite(.x, 0.10),
            median = ~ quantile_finite(.x, 0.50),
            p90 = ~ quantile_finite(.x, 0.90)
          )
        ),
        .groups = "drop"
      ) %>%
      left_join(observed_joint_summary, by = "condition")

    print(prior_rt_check)
    print(observed_rt_summary)
    print(prior_joint_check)
    write.csv(
      prior_rt_check,
      file.path(output_dir, "prior-predictive-rt-summary.csv"),
      row.names = FALSE
    )
    write.csv(
      prior_joint_check,
      file.path(output_dir, "prior-predictive-joint-summary.csv"),
      row.names = FALSE
    )
    write.csv(
      prior_joint_summary,
      file.path(output_dir, "prior-predictive-joint-draws.csv"),
      row.names = FALSE
    )

    prior_rt_plot_data <- prior_rt_summary %>%
      select(draw, condition, q50, q95, q99) %>%
      pivot_longer(
        cols = c(q50, q95, q99),
        names_to = "statistic",
        values_to = "seconds"
      )
    observed_rt_plot_data <- observed_rt_summary %>%
      select(condition, q50, q95, q99) %>%
      pivot_longer(
        cols = c(q50, q95, q99),
        names_to = "statistic",
        values_to = "seconds"
      )

    prior_rt_plot <- ggplot(
      prior_rt_plot_data,
      aes(x = condition, y = seconds)
    ) +
      geom_boxplot(outlier.alpha = 0.15) +
      geom_point(
        data = observed_rt_plot_data,
        aes(x = condition, y = seconds),
        colour = "red",
        size = 2
      ) +
      facet_wrap(~ statistic, scales = "free_y") +
      scale_y_log10() +
      labs(
        title = "Prior-predictive reaction-time quantiles",
        subtitle = "Red points show observed data; boxes show simulated datasets",
        x = "Condition",
        y = "Reaction time (seconds)"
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
  }

# Once the prior-predictive checks are satisfactory (are capable of representing macro patterns in the data), fit the model to the observed data. 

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
  "beta_t0_word_length",
  "sc",
  paste0("tau[", 1:4, "]"),
  paste0("omega_sq[", 1:2, "]")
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
  "sc", # scaling parameter
  "t0_at_mean_word_length", # non-decision time at mean word length
  "beta_t0_word_length", # effect of word length on non-decision time
  "tau" # thresholds
)

# Label condition- and participant-level parameters in the summary table
population_posterior_summaries <- joint_fit$summary(
  variables = population_parameters
) %>%
  mutate(
    condition = case_when(
      grepl("^t0_at_mean_word_length", variable) ~ "Participant",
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
  "beta_t0_word_length", # effect of word length on non-decision time
  "tau[1]", # first threshold
  "tau[2]", # second threshold
  "tau[3]", # third threshold
  "tau[4]" # fourth threshold
)

# Preparing posterior draws for plotting
posterior_draws <- as_draws_df(
  joint_fit$draws(variables = plot_parameters)
) %>%
  select(-.chain, -.iteration, -.draw) %>%
  pivot_longer(everything(), names_to = "parameter", values_to = "value") %>%
  mutate(
    condition = case_when(
      grepl("^tau", parameter) ~ "shared",
      grepl("^beta_t0_word_length$", parameter) ~ "shared",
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
  variables = "t0_at_mean_word_length"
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
    title = "Participant non-decision times at mean word length",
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
