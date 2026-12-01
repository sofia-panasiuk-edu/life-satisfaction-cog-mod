### Cleaning Code - Pilot Life Satisfaction Responses 
### Author: Sofia Panasiuk
### Date: 2026-11-02

# This script reads each participant's JATOS export, flattens the JSON metadata,
# and reshapes the item-level trial responses into a participant-by-item dataframe.
# The outputs keep the original participant/system information while adding one
# column for each item response metric. They include the existing cleaning, a
# separate version with participant-specific slow RT outliers removed, and an
# anonymized version without open-text response or language/ethnicity details.

## Load necessary libraries
library(dplyr)
library(jsonlite)
library(tidyr)

### 1. Define the base directory containing all participant folders
# Each participant folder is organized as:
# data/jatos_results_20260817191744/study_result_51/comp-result_51/data.txt
# where the numeric suffix is the participant ID.
base_dir <- "data/jatos_results_20260817191744"

# List all top-level participant folders and keep only those whose names match
# the pattern "study_result_XX".
participant_dirs <- list.dirs(base_dir, recursive = FALSE, full.names = TRUE)
participant_dirs <- participant_dirs[grepl("^study_result_", basename(participant_dirs))]

### 2. Flatten each participant's JSON file into one row of participant-level data
# This creates a dataframe with one row per participant and all top-level JSON values
# flattened into column names such as "session_info.study_version".
participant_rows <- lapply(participant_dirs, function(participant_dir) {
  # Extract the participant ID from the folder name, e.g. "study_result_51" -> 51
  id <- as.integer(sub("^study_result_([0-9]+)$", "\\1", basename(participant_dir)))

  # Build the path to the participant's comp-result folder and the JSON data file
  comp_dir <- file.path(participant_dir, paste0("comp-result_", id))
  data_file <- file.path(comp_dir, "data.txt")

  # Skip any participant folder that is missing the expected data file
  if (!file.exists(data_file)) {
    return(NULL)
  }

  # Read the raw JSON data for this participant
  raw_json <- fromJSON(data_file, simplifyVector = FALSE)

  # Convert the nested list to a single vector with names, then to a one-row dataframe
  # This automatically creates columns when names differ across participants.
  row_vector <- unlist(raw_json, recursive = TRUE, use.names = TRUE)
  row_df <- as.data.frame(t(row_vector), stringsAsFactors = FALSE)

  # Add ID as the first column and move it to the front for consistency
  row_df$ID <- id
  row_df <- row_df[, c("ID", setdiff(names(row_df), "ID"))]

  row_df
})

# Remove any NULL entries from folders without valid data files
participant_rows <- Filter(Negate(is.null), participant_rows)

# Combine all participant-level rows into one dataframe
pilot_data <- bind_rows(participant_rows)

### 3. Create item-level trial data while preserving participant metadata separately
# We keep this as a long-format item dataframe so each response is a row.
# Later, we widen it to a participant-by-item structure.
participant_item_rows <- lapply(participant_dirs, function(participant_dir) {
  # Extract participant ID from folder name
  id <- as.integer(sub("^study_result_([0-9]+)$", "\\1", basename(participant_dir)))

  # Build data path for this participant
  comp_dir <- file.path(participant_dir, paste0("comp-result_", id))
  data_file <- file.path(comp_dir, "data.txt")

  # Skip missing data files
  if (!file.exists(data_file)) {
    return(NULL)
  }

  # Read the participant JSON
  raw_json <- fromJSON(data_file, simplifyVector = FALSE)

  # Extract the random item presentation order from the JSON metadata.
  # This list contains the item IDs in the order participants saw them.
  presentation_ids <- unlist(raw_json$presented_main_items$ids, use.names = FALSE)

  # Keep both construct-item responses and attention checks. Attention checks
  # have no item_id, so assign names based on their order within the trial list.
  attention_check_number <- 0L
  response_trials <- lapply(raw_json$trials, function(trial) {
    trial_role <- if (is.null(trial$trial_role)) NA_character_ else as.character(trial$trial_role)
    if (!(trial_role %in% c("response", "attention_check"))) {
      return(NULL)
    }

    # item_id identifies which construct item was answered
    item_id <- if (trial_role == "attention_check") {
      attention_check_number <<- attention_check_number + 1L
      paste0("attention_check", attention_check_number)
    } else if (is.null(trial$item_id)) {
      NA_character_
    } else {
      as.character(trial$item_id)
    }

    # presentation_order indicates where that item appeared in the randomized sequence
    presentation_order <- if (is.na(item_id) || !(item_id %in% presentation_ids)) {
      NA_integer_
    } else {
      match(item_id, presentation_ids)
    }

    # Build a clean row for this item response, including participant ID and response metadata
    tibble::tibble(
      ID = id,
      item_id = item_id,
      item_index = if (is.null(trial$item_index)) NA_integer_ else as.integer(trial$item_index),
      presentation_order = presentation_order,
      rt = if (is.null(trial$rt)) NA_integer_ else as.integer(trial$rt),
      response_key = if (is.null(trial$response_key)) NA_character_ else as.character(trial$response_key),
      response_value = if (is.null(trial$response_value)) NA_real_ else as.numeric(trial$response_value),
      trial_index = if (is.null(trial$trial_index)) NA_integer_ else as.integer(trial$trial_index),
      block = if (is.null(trial$block)) NA_character_ else as.character(trial$block),
      trial_role = trial_role,
      correct = if (is.null(trial$correct)) NA else as.logical(trial$correct)
    )
  })

  # Bind all response trials for this participant into a dataframe
  dplyr::bind_rows(response_trials)
})

# Remove any NULL participant entries and stack the remaining response rows into one table
participant_item_rows <- Filter(Negate(is.null), participant_item_rows)
pilot_item_data <- dplyr::bind_rows(participant_item_rows)

### 4. Reshape item responses into a wide participant-by-item table
# Each item gets its own set of columns, e.g.:
# CSLSS72_item_index, CSLSS72_rt, CSLSS72_response_key, CSLSS72_response_value
pilot_item_wide <- pilot_item_data %>%
  select(ID, item_id, item_index, presentation_order, rt, response_key, response_value, trial_index, block, trial_role, correct) %>%
  pivot_wider(
    id_cols = ID,
    names_from = item_id,
    values_from = c(item_index, presentation_order, rt, response_key, response_value, trial_index, block, trial_role, correct),
    names_glue = "{item_id}_{.value}"
  )

### 5. Merge participant metadata back with item-level wide columns
# This preserves all original participant info (system info, session metadata, etc.)
# while adding the item-wise response columns.
pilot_wide <- pilot_data %>%
  left_join(pilot_item_wide, by = "ID")

### 6. Remove participants who declined consent or failed an attention check
participant_eligibility <- lapply(participant_dirs, function(participant_dir) {
  id <- as.integer(sub("^study_result_([0-9]+)$", "\\1", basename(participant_dir)))
  comp_dir <- file.path(participant_dir, paste0("comp-result_", id))
  data_file <- file.path(comp_dir, "data.txt")
  raw_json <- fromJSON(data_file, simplifyVector = FALSE)
  trials <- raw_json$trials
  consent_trial <- Filter(function(trial) {
    identical(trial$trial_role, "consent")
  }, trials)
  attention_trials <- Filter(function(trial) {
    identical(trial$trial_role, "attention_check")
  }, trials)
  consent_choice <- if (length(consent_trial) == 0L) NA_character_ else as.character(consent_trial[[1]]$consent_choice)
  attention_correct <- vapply(attention_trials, function(trial) {
    isTRUE(trial$correct)
  }, logical(1))
  data.frame(
    ID = id,
    consent_choice = consent_choice,
    attention_checks_passed = length(attention_correct) == 2L && all(attention_correct)
  )
}) %>%
  bind_rows()

pilot_wide <- pilot_wide %>%
  left_join(participant_eligibility, by = "ID") %>%
  filter(!is.na(consent_choice), consent_choice != "decline", attention_checks_passed) %>%
  select(-consent_choice, -attention_checks_passed, -matches("^attention_check[1-2]_"))

### 7. Rename colums for clarity
pilot_wide <- pilot_wide %>%
  rename(
    study = session_info.study_version,
    window_width_in = session_info.window_inner_width,
    window_height_in = session_info.window_inner_height,
    window_width_out = session_info.window_outer_width,
    window_height_out = session_info.window_outer_height,
    screen_width = session_info.screen_width,
    screen_height = session_info.screen_height,
    pixel_ratio = session_info.device_pixel_ratio,
    timezone_offset = session_info.timezone_offset_minutes,
    user_system = session_info.user_agent,
    practice1_index = PRACTICE1_item_index,
    practice1_rt = PRACTICE1_rt,
    practice1_response_key = PRACTICE1_response_key,
    practice1_response_value = PRACTICE1_response_value,
    practice2_index = PRACTICE2_item_index,
    practice2_rt = PRACTICE2_rt,
    practice2_response_key = PRACTICE2_response_key,
    practice2_response_value = PRACTICE2_response_value,
    practice3_index = PRACTICE3_item_index,
    practice3_rt = PRACTICE3_rt,
    practice3_response_key = PRACTICE3_response_key,
    practice3_response_value = PRACTICE3_response_value,
    practice4_index = PRACTICE4_item_index,
    practice4_rt = PRACTICE4_rt,
    practice4_response_key = PRACTICE4_response_key,
    practice4_response_value = PRACTICE4_response_value,
    practice5_index = PRACTICE5_item_index,
    practice5_rt = PRACTICE5_rt,
    practice5_response_key = PRACTICE5_response_key,
    practice5_response_value = PRACTICE5_response_value,
    MSLSS40_index = MSLSS40_presentation_order,
    MSLSS40_rt = MSLSS40_rt,
    MSLSS40_response_key = MSLSS40_response_key,
    MSLSS40_response_value = MSLSS40_response_value,
    SWLS4_THIS_YEAR_index = SWLS4_THIS_YEAR_presentation_order,
    SWLS4_THIS_YEAR_rt = SWLS4_THIS_YEAR_rt,
    SWLS4_THIS_YEAR_response_key = SWLS4_THIS_YEAR_response_key,
    SWLS4_THIS_YEAR_response_value = SWLS4_THIS_YEAR_response_value,
    LISAT5_index = LISAT5_presentation_order,
    LISAT5_rt = LISAT5_rt,
    LISAT5_response_key = LISAT5_response_key,
    LISAT5_response_value = LISAT5_response_value,
    CSLSS5_index = CSLSS5_presentation_order,
    CSLSS5_rt = CSLSS5_rt,
    CSLSS5_response_key = CSLSS5_response_key,
    CSLSS5_response_value = CSLSS5_response_value,
    LISAT6_index = LISAT6_presentation_order,
    LISAT6_rt = LISAT6_rt,
    LISAT6_response_key = LISAT6_response_key,
    LISAT6_response_value = LISAT6_response_value,
    CSLSS55_index = CSLSS55_presentation_order,
    CSLSS55_rt = CSLSS55_rt,
    CSLSS55_response_key = CSLSS55_response_key,
    CSLSS55_response_value = CSLSS55_response_value,
    SWLS1_OVERALL_index = SWLS1_OVERALL_presentation_order,
    SWLS1_OVERALL_rt = SWLS1_OVERALL_rt,
    SWLS1_OVERALL_response_key = SWLS1_OVERALL_response_key,
    SWLS1_OVERALL_response_value = SWLS1_OVERALL_response_value,
    CSLSS81N_index = CSLSS81N_presentation_order,
    CSLSS81N_rt = CSLSS81N_rt,
    CSLSS81N_response_key = CSLSS81N_response_key,
    CSLSS81N_response_value = CSLSS81N_response_value,
    SWLS2_OVERALL_index = SWLS2_OVERALL_presentation_order,
    SWLS2_OVERALL_rt = SWLS2_OVERALL_rt,
    SWLS2_OVERALL_response_key = SWLS2_OVERALL_response_key,
    SWLS2_OVERALL_response_value = SWLS2_OVERALL_response_value,
    LISAT7_index = LISAT7_presentation_order,
    LISAT7_rt = LISAT7_rt,
    LISAT7_response_key = LISAT7_response_key,
    LISAT7_response_value = LISAT7_response_value,
    SWLS4_OVERALL_index = SWLS4_OVERALL_presentation_order,
    SWLS4_OVERALL_rt = SWLS4_OVERALL_rt,
    SWLS4_OVERALL_response_key = SWLS4_OVERALL_response_key,
    SWLS4_OVERALL_response_value = SWLS4_OVERALL_response_value,
    CSLSS48_index = CSLSS48_presentation_order,
    CSLSS48_rt = CSLSS48_rt,
    CSLSS48_response_key = CSLSS48_response_key,
    CSLSS48_response_value = CSLSS48_response_value,
    MSLSS7_index = MSLSS7_presentation_order,
    MSLSS7_rt = MSLSS7_rt,
    MSLSS7_response_key = MSLSS7_response_key,
    MSLSS7_response_value = MSLSS7_response_value,
    CSLSS20_index = CSLSS20_presentation_order,
    CSLSS20_rt = CSLSS20_rt,
    CSLSS20_response_key = CSLSS20_response_key,
    CSLSS20_response_value = CSLSS20_response_value,
    SWLS3_RIGHT_NOW_index = SWLS3_RIGHT_NOW_presentation_order,
    SWLS3_RIGHT_NOW_rt = SWLS3_RIGHT_NOW_rt,
    SWLS3_RIGHT_NOW_response_key = SWLS3_RIGHT_NOW_response_key,
    SWLS3_RIGHT_NOW_response_value = SWLS3_RIGHT_NOW_response_value,
    SWLS5_THIS_YEAR_index = SWLS5_THIS_YEAR_presentation_order,
    SWLS5_THIS_YEAR_rt = SWLS5_THIS_YEAR_rt,
    SWLS5_THIS_YEAR_response_key = SWLS5_THIS_YEAR_response_key,
    SWLS5_THIS_YEAR_response_value = SWLS5_THIS_YEAR_response_value,
    SWLS3_OVERALL_index = SWLS3_OVERALL_presentation_order,
    SWLS3_OVERALL_rt = SWLS3_OVERALL_rt,
    SWLS3_OVERALL_response_key = SWLS3_OVERALL_response_key,
    SWLS3_OVERALL_response_value = SWLS3_OVERALL_response_value,
    CSLSS72_index = CSLSS72_presentation_order,
    CSLSS72_rt = CSLSS72_rt,
    CSLSS72_response_key = CSLSS72_response_key,
    CSLSS72_response_value = CSLSS72_response_value,
    SWLS2_RIGHT_NOW_index = SWLS2_RIGHT_NOW_presentation_order,
    SWLS2_RIGHT_NOW_rt = SWLS2_RIGHT_NOW_rt,
    SWLS2_RIGHT_NOW_response_key = SWLS2_RIGHT_NOW_response_key,
    SWLS2_RIGHT_NOW_response_value = SWLS2_RIGHT_NOW_response_value,
    CSLSS86N_index = CSLSS86N_presentation_order,
    CSLSS86N_rt = CSLSS86N_rt,
    CSLSS86N_response_key = CSLSS86N_response_key,
    CSLSS86N_response_value = CSLSS86N_response_value,
    SWLS1_RIGHT_NOW_index = SWLS1_RIGHT_NOW_presentation_order,
    SWLS1_RIGHT_NOW_rt = SWLS1_RIGHT_NOW_rt,
    SWLS1_RIGHT_NOW_response_key = SWLS1_RIGHT_NOW_response_key,
    SWLS1_RIGHT_NOW_response_value = SWLS1_RIGHT_NOW_response_value,
    CSLSS23_index = CSLSS23_presentation_order,
    CSLSS23_rt = CSLSS23_rt,
    CSLSS23_response_key = CSLSS23_response_key,
    CSLSS23_response_value = CSLSS23_response_value,
    SWLS5_OVERALL_index = SWLS5_OVERALL_presentation_order,
    SWLS5_OVERALL_rt = SWLS5_OVERALL_rt,
    SWLS5_OVERALL_response_key = SWLS5_OVERALL_response_key,
    SWLS5_OVERALL_response_value = SWLS5_OVERALL_response_value,
    MSLSS19_index = MSLSS19_presentation_order,
    MSLSS19_rt = MSLSS19_rt,
    MSLSS19_response_key = MSLSS19_response_key,
    MSLSS19_response_value = MSLSS19_response_value,
    writing_condition = session_info.writing_condition,
    writing_response = trials.writing_response,
    writing_wordcount = trials.writing_word_count,
    fluency_response = trials.fluency_response,
    fluency_wordcount = trials.fluency_word_count,
    domain1 = trials.response.life_domains1,
    domain2 = trials.response.life_domains2,
    domain3 = trials.response.life_domains3,
    domain4 = trials.response.life_domains4,
    domain5 = trials.response.life_domains5,
    domain6 = trials.response.life_domains6,
    domain7 = trials.response.life_domains7,
    domain8 = trials.response.life_domains8,
    age = trials.response.age,
    gender = trials.response.gender,
    gender_other = trials.response.gender_self_describe,
    ethnicity = trials.response.race_ethnicity,
    ethnicity_other = trials.response.race_ethnicity_self_describe,
    first_language = trials.response.first_language,
    first_language_other = trials.response.first_language_other,
    home_language = trials.response.home_language,
    home_language_other = trials.response.home_language_other,
    MSLSS40_na = trials.response.na_MSLSS40,
    SWLS4_THIS_YEAR_na = trials.response.na_SWLS4_THIS_YEAR,
    LISAT5_na = trials.response.na_LISAT5,
    CSLSS5_na = trials.response.na_CSLSS5,
    LISAT6_na = trials.response.na_LISAT6,
    CSLSS55_na = trials.response.na_CSLSS55,
    SWLS1_OVERALL_na = trials.response.na_SWLS1_OVERALL,
    CSLSS81N_na = trials.response.na_CSLSS81N,
    SWLS2_OVERALL_na = trials.response.na_SWLS2_OVERALL,
    LISAT7_na = trials.response.na_LISAT7,
    SWLS4_OVERALL_na = trials.response.na_SWLS4_OVERALL,
    CSLSS48_na = trials.response.na_CSLSS48,
    MSLSS7_na = trials.response.na_MSLSS7,
    CSLSS20_na = trials.response.na_CSLSS20,
    SWLS3_RIGHT_NOW_na = trials.response.na_SWLS3_RIGHT_NOW,
    SWLS5_THIS_YEAR_na = trials.response.na_SWLS5_THIS_YEAR,
    SWLS3_OVERALL_na = trials.response.na_SWLS3_OVERALL,
    CSLSS72_na = trials.response.na_CSLSS72,
    SWLS2_RIGHT_NOW_na = trials.response.na_SWLS2_RIGHT_NOW,
    CSLSS86N_na = trials.response.na_CSLSS86N,
    SWLS1_RIGHT_NOW_na = trials.response.na_SWLS1_RIGHT_NOW,
    CSLSS23_na = trials.response.na_CSLSS23,
    SWLS5_OVERALL_na = trials.response.na_SWLS5_OVERALL,
    MSLSS19_na = trials.response.na_MSLSS19
  )

### 8. Mark items participants said did not apply to them as missing
main_item_names <- sub("_na$", "", grep("_na$", names(pilot_wide), value = TRUE))
non_applicable_counts <- setNames(vector("list", length(main_item_names)), main_item_names)
for (item in main_item_names) {
  na_values <- trimws(as.character(pilot_wide[[paste0(item, "_na")]]))
  non_applicable <- !is.na(na_values) & na_values == item
  non_applicable_counts[[item]] <- non_applicable
  for (suffix in c("_rt", "_response_key", "_response_value")) {
    column <- paste0(item, suffix)
    pilot_wide[[column]][non_applicable] <- NA
  }
}

non_applicable_item_summary <- bind_rows(lapply(main_item_names, function(item) {
  non_applicable <- non_applicable_counts[[item]]
  data.frame(
    item = item,
    n_participants = nrow(pilot_wide),
    n_non_applicable = sum(non_applicable),
    proportion_non_applicable = mean(non_applicable)
  )
}))

### 9. Remove participants with implausibly fast main-item trials (>10% of trials < 350 ms) and fast trials from retained participants
main_rt_columns <- grep("^(MSLSS|SWLS|LISAT|CSLSS).+_rt$", names(pilot_wide), value = TRUE)
rt_filter_summary <- pilot_wide %>%
  select(ID, all_of(main_rt_columns)) %>%
  rowwise() %>%
  mutate(
    n_trials_before_rt_filter = sum(!is.na(c_across(-ID))),
    n_fast_trials = sum(c_across(-ID) < 350, na.rm = TRUE),
    proportion_fast_trials = ifelse(
      n_trials_before_rt_filter == 0,
      NA_real_,
      n_fast_trials / n_trials_before_rt_filter
    ),
    remove_participant = proportion_fast_trials > 0.10, 
  ) %>%
  ungroup()

removed_ids <- rt_filter_summary %>%
  filter(remove_participant) %>%
  pull(ID)

rt_filter_data_loss_summary <- data.frame(
  metric = c(
    "participants_before_rt_filter",
    "participants_removed_for_fast_trials",
    "participants_retained_after_rt_filter",
    "applicable_trials_before_rt_filter",
    "fast_trials_removed_from_retained_participants",
    "applicable_trials_after_rt_filter",
    "proportion_trials_removed_from_retained_participants"
  ),
  value = c(
    nrow(pilot_wide),
    length(removed_ids),
    nrow(pilot_wide) - length(removed_ids),
    sum(rt_filter_summary$n_trials_before_rt_filter),
    sum(rt_filter_summary$n_fast_trials[!rt_filter_summary$remove_participant]),
    sum(rt_filter_summary$n_trials_before_rt_filter[!rt_filter_summary$remove_participant]) -
      sum(rt_filter_summary$n_fast_trials[!rt_filter_summary$remove_participant]),
    sum(rt_filter_summary$n_fast_trials[!rt_filter_summary$remove_participant]) /
      sum(rt_filter_summary$n_trials_before_rt_filter[!rt_filter_summary$remove_participant])
  )
)

pilot_wide <- pilot_wide %>%
  filter(!(ID %in% removed_ids))

for (item in main_item_names) {
  rt_column <- paste0(item, "_rt")
  fast_trials <- !is.na(pilot_wide[[rt_column]]) & pilot_wide[[rt_column]] < 350
  for (suffix in c("_rt", "_response_key", "_response_value")) {
    column <- paste0(item, suffix)
    pilot_wide[[column]][fast_trials] <- NA
  }
}

### 10. Select only the variables created in the rename step above
# Keep the canonical renamed columns (e.g., SWLS1_OVERALL_index) and drop the redundant
# raw item/trial index columns that are duplicates of the same information.
pilot_wide <- pilot_wide %>%
  select(
    ID,
    study:user_system,
    matches("^(practice[1-5]_(index|rt|response_key|response_value)|MSLSS[0-9]+_(index|rt|response_key|response_value|na)|SWLS[0-9]+_[A-Z_]+_(index|rt|response_key|response_value|na)|LISAT[0-9]+_(index|rt|response_key|response_value|na)|CSLSS[0-9A-Z]+_(index|rt|response_key|response_value|na)|writing_condition|writing_response|writing_wordcount|fluency_response|fluency_wordcount|domain[1-8]|age|gender|gender_other|ethnicity|ethnicity_other|first_language|first_language_other|home_language|home_language_other)$")) %>%
    select(-matches(".+(_item_index|_trial_index)$"))

### 11. Edit the responses of the response fluency to standardize presentation of the responses
pilot_wide <- pilot_wide %>%
  mutate(
    fluency_response = ifelse(
      is.na(fluency_response),
      NA_character_,
      gsub("\\r?\\n", ", ", fluency_response)
    )
  )

# Correct specific responses that were stored with inconsistent separators or bullet markers
pilot_wide$fluency_response[10] <- "student, sister, high-acheiver, perfectionist, ambivert, happy "
pilot_wide$fluency_response[8] <- "student, mentally ill, good financial standing, taken, employed, good family"
pilot_wide$fluency_response[5] <- "like movies, jack of all trades, master of nothing, lack discipline, funny, "

### 12. Create a version with participant-specific slow RT outliers removed
# Calculate each participant's mean and SD across the main-item RTs retained above.
participant_mean_rt <- rowMeans(pilot_wide[main_rt_columns], na.rm = TRUE)
participant_sd_rt <- apply(pilot_wide[main_rt_columns], 1, sd, na.rm = TRUE)
pilot_wide_3sd <- pilot_wide

for (item in main_item_names) {
  rt_column <- paste0(item, "_rt")
  outlier_trials <- !is.na(pilot_wide_3sd[[rt_column]]) &
    is.finite(participant_mean_rt) &
    is.finite(participant_sd_rt) &
    pilot_wide_3sd[[rt_column]] > participant_mean_rt + 3 * participant_sd_rt

  for (suffix in c("_rt", "_response_key", "_response_value")) {
    column <- paste0(item, suffix)
    pilot_wide_3sd[[column]][outlier_trials] <- NA
  }
}

### 13. Create a codebook for the cleaned data
codebook <- data.frame(
  variable = names(pilot_wide),
  description = vapply(names(pilot_wide), function(v) {
    if (v == "ID") {
      "Participant ID"
    } else if (v == "study") {
      "Study version"
    } else if (v %in% c("window_width_in", "window_height_in", "window_width_out", "window_height_out", "screen_width", "screen_height")) {
      "Display/window dimension in pixels"
    } else if (v == "pixel_ratio") {
      "Device pixel ratio"
    } else if (v == "timezone_offset") {
      "Time zone offset in minutes"
    } else if (v == "user_system") {
      "User agent / system information"
    } else if (grepl("_index$", v)) {
      "Item index in the original presentation order"
    } else if (grepl("_rt$", v)) {
      "Response time in milliseconds"
    } else if (grepl("_response_key$", v)) {
      "Response key pressed by the participant"
    } else if (grepl("_response_value$", v)) {
      "Numeric response value"
    } else if (grepl("_na$", v)) {
      "Missing-response indicator for the item"
    } else if (v == "writing_condition") {
      "Writing condition assignment"
    } else if (v == "writing_response") {
      "Written response text"
    } else if (v == "writing_wordcount") {
      "Word count of the written response"
    } else if (v == "fluency_response") {
      "Fluency response item response"
    } else if (v == "fluency_wordcount") {
      "Word count of the fluency response"
    } else if (grepl("^domain[1-8]$", v)) {
      "Life domain rating or endorsement"
    } else if (v == "age") {
      "Participant age"
    } else if (v == "gender") {
      "Participant gender"
    } else if (v == "gender_other") {
      "Open-text gender self-description"
    } else if (v == "ethnicity") {
      "Participant race/ethnicity category"
    } else if (v == "ethnicity_other") {
      "Open-text ethnicity self-description"
    } else if (v == "first_language") {
      "Participant first language"
    } else if (v == "first_language_other") {
      "Open-text first-language specification"
    } else if (v == "home_language") {
      "Participant home language"
    } else if (v == "home_language_other") {
      "Open-text home-language specification"
    } else if (grepl("^(practice[1-5]|MSLSS|SWLS|LISAT|CSLSS)", v)) {
      "Life satisfaction item response variable"
    } else {
      "Variable from the cleaned pilot dataset"
    }
  }, character(1)),
  stringsAsFactors = FALSE
)

### 14. Save cleaned datasets and the codebook to CSV files
pilot_wide_anon <- pilot_wide %>%
  select(-writing_response, -fluency_response, -ethnicity_other,
         -first_language_other, -home_language_other)

write.csv(pilot_wide, "cleaned_pilot_data.csv", row.names = FALSE)
write.csv(pilot_wide_3sd, "cleaned_pilot_data_3sd.csv", row.names = FALSE)
write.csv(pilot_wide_anon, "cleaned_anon_pilot_data.csv", row.names = FALSE)
write.csv(codebook, "cleaned_pilot_data_codebook.csv", row.names = FALSE)
# End of script
