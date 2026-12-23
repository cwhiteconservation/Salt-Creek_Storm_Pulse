#Recovery Section:
# SECTION R1: RESTART-SESSION RECOVERY
# Purpose:
# - Reload saved project outputs after an R session restart.
# - Re-import the finalized network.
# - Recreate the objects needed for network routing.
# - Avoid rerunning storm selection and ArcGIS preparation.

library(readr)
library(dplyr)
library(lubridate)
library(ggplot2)
library(sf)
library(tibble)
library(patchwork)
library(gifski)

if (!requireNamespace("igraph", quietly = TRUE)) {
  install.packages("igraph")
}

library(igraph)

event <- read_csv(
  "data/event.csv",
  show_col_types = FALSE
)

event_with_discharge <- read_csv(
  "data/event_with_discharge.csv",
  show_col_types = FALSE
)

event_context <- read_csv(
  "data/event_context.csv",
  show_col_types = FALSE
)

event_with_effective_precipitation <-
  read_csv(
    "data/event_with_effective_precipitation.csv",
    show_col_types = FALSE
  )

selected_event_summary_final <-
  read_csv(
    "outputs/selected_event_summary.csv",
    show_col_types = FALSE
  )

network_gpkg <-
  "C:/ArcGIS_Projects/Salt_Creek_Synthetic_Streams_Project/Salt_Creek_Synthetic_Network.gpkg"

network_layers <- st_layers(network_gpkg)

network <- st_read(
  network_gpkg,
  layer = network_layers$name[1],
  quiet = TRUE
)

required_network_fields <- c(
  "reach_id",
  "from_node",
  "to_node",
  "strahler_order",
  "length_m",
  "elev_up_m",
  "elev_dn_m",
  "slope_dec",
  "slope_pct"
)

network_contract <- network |>
  select(all_of(required_network_fields))

gage_reach_id <- 39784

runoff_coefficient <- 0.00796

print(nrow(event_with_effective_precipitation))
print(nrow(network_contract))
print(gage_reach_id)










#START Download requierd packages





install.packages(c(
  "readr",
  "dplyr",
  "lubridate",
  "ggplot2",
  "sf" , 
  "readxl" , 
  "igraph" , 
  "patchwork" , 
  "gifski"
)) 

folders <- c("R", "data", "outputs", "figures")

for (folder in folders) {
  dir.create(folder, showWarnings = FALSE)
}

if (!file.exists("index.qmd")) {
  file.create("index.qmd")
}

if (!file.exists("README.md")) {
  file.create("README.md")
}

# SECTION 1: LOAD REQUIRED PACKAGES
# Purpose:
# - Load packages used for data import, manipulation,
#   date-time handling, and plotting.

library(readr)
library(dplyr)
library(lubridate)
library(ggplot2)

# SECTION 2: IMPORT AND VALIDATE PRECIPITATION DATA
# Purpose:
# - Define the relative path to the Giovanni precipitation CSV.
# - Skip Giovanni metadata lines.
# - Keep the timestamp as character during import.
# - Treat -9999 as a missing-value code.
# - Preserve the original CSV file on disk.

precip_path <-
  "PrecipitationDATANLDAS_FORA0125_H_2_0_Rainf.19870101-20261201.115W_33N_114W_34N.csv"

precip_raw <- read_csv(
  precip_path,
  skip = 8,
  na = c("", "-9999"),
  col_types = cols(
    .default = col_character()
  ),
  show_col_types = FALSE
)

names(precip_raw)
glimpse(precip_raw)
head(precip_raw)


# SECTION 3: CREATE THE CLEAN PRECIPITATION WORKING TABLE
# Purpose:
# - Rename the imported columns to transparent working names.
# - Parse timestamps as UTC.
# - Convert precipitation values from character to numeric.
# - Create an in-memory working table without modifying the source CSV.

precip_clean <- precip_raw |>
  rename(
    time_raw = time,
    precip_value = mean_NLDAS_FORA0125_H_2_0_Rainf
  ) |>
  mutate(
    time = ymd_hms(
      time_raw,
      tz = "UTC",
      quiet = FALSE
    ),
    precip_mm = as.numeric(precip_value)
  )


# SECTION 4: CHECK PRECIPITATION DATA COMPLETENESS
# Purpose:
# - Report the time range.
# - Count missing timestamps and precipitation values.
# - Check the precipitation value range.

precip_clean |>
  summarise(
    first_time = min(time, na.rm = TRUE),
    last_time = max(time, na.rm = TRUE),
    number_of_rows = n(),
    missing_time = sum(is.na(time)),
    missing_precipitation = sum(is.na(precip_mm)),
    minimum_precipitation = min(precip_mm, na.rm = TRUE),
    maximum_precipitation = max(precip_mm, na.rm = TRUE)
  )
# SECTION 4B: PRINT THE COMPLETE PRECIPITATION CHECK
# Purpose:
# - Print every completeness result without abbreviated columns.

precip_summary <- precip_clean |>
  summarise(
    first_time = min(time, na.rm = TRUE),
    last_time = max(time, na.rm = TRUE),
    number_of_rows = n(),
    missing_time = sum(is.na(time)),
    missing_precipitation = sum(is.na(precip_mm)),
    minimum_precipitation = min(precip_mm, na.rm = TRUE),
    maximum_precipitation = max(precip_mm, na.rm = TRUE)
  )

print(precip_summary, width = Inf)

# SECTION 5: CHECK HOURLY TIME INTERVALS
# Purpose:
# - Confirm that consecutive precipitation records are one hour apart.
# - Count intervals that are not exactly one hour.


precip_times <- precip_clean |>
  arrange(time) |>
  pull(time)

interval_hours <- as.numeric(
  diff(precip_times),
  units = "hours"
)

tibble(
  minimum_interval_hours = min(interval_hours, na.rm = TRUE),
  maximum_interval_hours = max(interval_hours, na.rm = TRUE),
  non_hourly_intervals = sum(
    interval_hours != 1,
    na.rm = TRUE
  )
)

# SECTION 6: IDENTIFY PRECIPITATION EVENT CANDIDATES
# Purpose:
# - Classify hours with at least 0.5 mm/hour as wet hours.
# - Group wet hours into candidate events.
# - Require more than 12 hours between wet hours to start a new event.
# - Summarise precipitation totals and timing.
# - Do not yet apply discharge-response criteria.

wet_hour_threshold_mm <- 0.5
minimum_dry_hours_between_events <- 12

wet_hours <- precip_clean |>
  filter(
    !is.na(time),
    !is.na(precip_mm),
    precip_mm >= wet_hour_threshold_mm
  ) |>
  arrange(time) |>
  mutate(
    gap_hours = as.numeric(
      difftime(time, lag(time), units = "hours")
    ),
    new_event = if_else(
      is.na(gap_hours) |
        gap_hours > minimum_dry_hours_between_events,
      1L,
      0L
    ),
    event_id = cumsum(new_event)
  )

precip_event_candidates <- wet_hours |>
  group_by(event_id) |>
  summarise(
    event_start = min(time),
    event_end = max(time),
    event_duration_hours =
      as.numeric(difftime(event_end, event_start, units = "hours")) + 1,
    wet_hour_count = n(),
    total_precip_mm = sum(precip_mm, na.rm = TRUE),
    maximum_hourly_precip_mm = max(precip_mm, na.rm = TRUE),
    maximum_precip_time =
      time[which.max(precip_mm)],
    .groups = "drop"
  ) |>
  arrange(desc(total_precip_mm))

print(
  precip_event_candidates,
  n = 20,
  width = Inf
)
# SECTION 7: INSPECT DISCHARGE TIME STRUCTURE
# Purpose:
# - Confirm discharge units and time zone.
# - Check the range and number of discharge observations.
# - Check whether timestamps are duplicated.
# - Estimate the underlying discharge sampling interval.
# - Prepare for event-level discharge completeness checks.

discharge_time_summary <- discharge |>
  summarise(
    first_time = min(time, na.rm = TRUE),
    last_time = max(time, na.rm = TRUE),
    number_of_rows = n(),
    unique_timestamps = n_distinct(time),
    missing_time = sum(is.na(time)),
    missing_discharge = sum(is.na(value)),
    minimum_discharge = min(value, na.rm = TRUE),
    maximum_discharge = max(value, na.rm = TRUE)
  )

print(discharge_time_summary, width = Inf)

print(unique(discharge$unit_of_measure))
print(unique(discharge$parameter_code))
print(unique(discharge$statistic_id))

duplicate_timestamp_summary <- discharge |>
  count(time, name = "records_at_timestamp") |>
  summarise(
    duplicated_timestamps = sum(records_at_timestamp > 1),
    maximum_records_at_one_timestamp =
      max(records_at_timestamp)
  )

print(duplicate_timestamp_summary, width = Inf)

discharge_times <- discharge |>
  filter(!is.na(time)) |>
  distinct(time) |>
  arrange(time) |>
  pull(time)

discharge_intervals_minutes <- as.numeric(
  diff(discharge_times),
  units = "mins"
)

discharge_interval_summary <- tibble(
  minimum_interval_minutes =
    min(discharge_intervals_minutes, na.rm = TRUE),
  median_interval_minutes =
    median(discharge_intervals_minutes, na.rm = TRUE),
  maximum_interval_minutes =
    max(discharge_intervals_minutes, na.rm = TRUE)
)

print(discharge_interval_summary, width = Inf)



# SECTION 8: EVALUATE DISCHARGE RESPONSE FOR EACH EVENT
# Purpose:
# - Calculate a 12-hour pre-storm median discharge baseline.
# - Search for discharge response through 24 hours after precipitation ends.
# - Check hourly discharge availability during the precipitation event.
# - Identify whether the discharge peak occurs after precipitation onset.
# - Identify whether the peak exceeds the pre-storm baseline.
#
# Documented assumptions:
# - Baseline window: 12 hours before event onset.
# - Response window: event start through 24 hours after event end.
# - Availability is calculated from event hours containing at least
#   one valid discharge observation.

baseline_hours <- 12
post_event_response_hours <- 24
required_discharge_availability <- 0.90

event_discharge_checks <- lapply(
  seq_len(nrow(precip_event_candidates)),
  function(i) {
    
    event_start <- precip_event_candidates$event_start[i]
    event_end <- precip_event_candidates$event_end[i]
    
    baseline_start <- event_start - hours(baseline_hours)
    response_end <-
      event_end + hours(post_event_response_hours)
    
    baseline_data <- discharge |>
      filter(
        time >= baseline_start,
        time < event_start,
        !is.na(value)
      )
    
    event_data <- discharge |>
      filter(
        time >= event_start,
        time <= event_end,
        !is.na(value)
      )
    
    response_data <- discharge |>
      filter(
        time >= event_start,
        time <= response_end,
        !is.na(value)
      )
    
    baseline_flow <- if (nrow(baseline_data) > 0) {
      median(baseline_data$value, na.rm = TRUE)
    } else {
      NA_real_
    }
    
    expected_event_hours <-
      as.numeric(
        difftime(event_end, event_start, units = "hours")
      ) + 1
    
    available_event_hours <- event_data |>
      mutate(event_hour = floor_date(time, unit = "hour")) |>
      summarise(
        available_hours = n_distinct(event_hour)
      ) |>
      pull(available_hours)
    
    if (length(available_event_hours) == 0) {
      available_event_hours <- 0
    }
    
    discharge_availability <-
      available_event_hours / expected_event_hours
    
    if (nrow(response_data) > 0) {
      peak_index <- which.max(response_data$value)
      peak_discharge <- response_data$value[peak_index]
      peak_discharge_time <- response_data$time[peak_index]
    } else {
      peak_discharge <- NA_real_
      peak_discharge_time <- as.POSIXct(
        NA,
        tz = "UTC"
      )
    }
    
    tibble(
      event_id =
        precip_event_candidates$event_id[i],
      event_start = event_start,
      event_end = event_end,
      total_precip_mm =
        precip_event_candidates$total_precip_mm[i],
      maximum_hourly_precip_mm =
        precip_event_candidates$maximum_hourly_precip_mm[i],
      baseline_start = baseline_start,
      baseline_end = event_start,
      baseline_flow_ft3s = baseline_flow,
      response_window_end = response_end,
      peak_discharge_ft3s = peak_discharge,
      peak_discharge_time = peak_discharge_time,
      peak_after_onset =
        !is.na(peak_discharge_time) &&
        peak_discharge_time > event_start,
      peak_above_baseline =
        !is.na(peak_discharge) &&
        !is.na(baseline_flow) &&
        peak_discharge > baseline_flow,
      expected_event_hours = expected_event_hours,
      available_event_hours = available_event_hours,
      discharge_availability =
        discharge_availability,
      discharge_availability_at_least_90pct =
        discharge_availability >=
        required_discharge_availability
    )
  }
) |>
  bind_rows()

event_discharge_checks <- event_discharge_checks |>
  arrange(desc(total_precip_mm))

print(
  event_discharge_checks,
  n = 20,
  width = Inf
)



# SECTION 9: INSPECT THE PROVISIONALLY SELECTED EVENT
# Purpose:
# - Select the largest event meeting all discharge criteria.
# - Define a 12-hour pre-storm and 24-hour post-storm inspection window.
# - Create precipitation and discharge tables for visual checking.
# - Convert observed discharge from ft^3/s to m^3/s for reporting.
# - Do not save event.csv until the inspection is complete.

selected_event <- event_discharge_checks |>
  filter(
    peak_after_onset,
    peak_above_baseline,
    discharge_availability_at_least_90pct
  ) |>
  arrange(desc(total_precip_mm)) |>
  slice(1)

print(selected_event, width = Inf)

selected_event_start <- selected_event$event_start
selected_event_end <- selected_event$event_end

inspection_start <-
  selected_event_start - hours(baseline_hours)

inspection_end <-
  selected_event_end + hours(post_event_response_hours)

selected_precipitation <- precip_clean |>
  filter(
    time >= inspection_start,
    time <= inspection_end
  )

selected_discharge <- discharge |>
  filter(
    time >= inspection_start,
    time <= inspection_end,
    !is.na(value)
  ) |>
  mutate(
    discharge_m3s = value * 0.0283168466
  )

selected_event_summary <- tibble(
  event_id = selected_event$event_id,
  event_start = selected_event_start,
  event_end = selected_event_end,
  inspection_start = inspection_start,
  inspection_end = inspection_end,
  total_precip_mm = selected_event$total_precip_mm,
  maximum_hourly_precip_mm =
    selected_event$maximum_hourly_precip_mm,
  maximum_precip_time =
    selected_event$maximum_precip_time,
  baseline_flow_ft3s =
    selected_event$baseline_flow_ft3s,
  peak_discharge_ft3s =
    selected_event$peak_discharge_ft3s,
  peak_discharge_m3s =
    selected_event$peak_discharge_ft3s * 0.0283168466,
  peak_discharge_time =
    selected_event$peak_discharge_time,
  discharge_availability =
    selected_event$discharge_availability
)

print(selected_event_summary, width = Inf)


# SECTION 10: PLOT THE SELECTED EVENT PRECIPITATION
# Purpose:
# - Display precipitation before, during, and after the selected event.
# - Mark event start and event end using UTC datetime values.

precipitation_plot <- ggplot(
  selected_precipitation,
  aes(x = time, y = precip_mm)
) +
  geom_col(fill = "steelblue") +
  geom_vline(
    xintercept = selected_event_start,
    linetype = "dashed",
    color = "darkgreen"
  ) +
  geom_vline(
    xintercept = selected_event_end,
    linetype = "dashed",
    color = "darkred"
  ) +
  labs(
    title = "Selected Storm Precipitation",
    subtitle = "Green and red lines mark event start and end",
    x = "Time (UTC)",
    y = "Precipitation (mm/hour)"
  ) +
  theme_minimal()

print(precipitation_plot)


# SECTION 11: PLOT THE SELECTED EVENT DISCHARGE
# Purpose:
# - Display observed discharge before, during, and after the event.
# - Mark the pre-storm baseline.
# - Mark precipitation-event start and end.
# - Mark the exact observed discharge peak time.

peak_time <- selected_event$peak_discharge_time

discharge_plot <- ggplot(
  selected_discharge,
  aes(x = time, y = discharge_m3s)
) +
  geom_line(color = "black") +
  geom_hline(
    yintercept =
      selected_event$baseline_flow_ft3s * 0.0283168466,
    linetype = "dashed",
    color = "orange"
  ) +
  geom_vline(
    xintercept = selected_event_start,
    linetype = "dashed",
    color = "darkgreen"
  ) +
  geom_vline(
    xintercept = selected_event_end,
    linetype = "dashed",
    color = "darkred"
  ) +
  geom_vline(
    xintercept = peak_time,
    linetype = "dotted",
    color = "red"
  ) +
  geom_point(
    data = selected_discharge |>
      filter(time == peak_time),
    color = "red",
    size = 3
  ) +
  labs(
    title = "Selected Storm Discharge Response",
    subtitle = "Red dotted line marks the observed discharge peak",
    x = "Time (UTC)",
    y = "Observed discharge (m³/s)"
  ) +
  theme_minimal()

print(discharge_plot)




# SECTION 12: SAVE THE VERIFIED PRECIPITATION EVENT
# Purpose:
# - Save the selected storm precipitation observations.
# - Preserve the exact UTC timestamps and precipitation values.
# - Create the Phase 1 event file without modifying source CSV files.
# - Discharge will be joined and prepared in Phase 2.

event <- selected_precipitation |>
  filter(
    time >= selected_event_start,
    time <= selected_event_end
  ) |>
  select(
    time,
    precip_mm
  ) |>
  arrange(time)

write_csv(
  event,
  "data/event.csv"
)

write_csv(
  selected_event_summary,
  "outputs/selected_event_summary.csv"
)

print(event, n = 10, width = Inf)

file.exists("data/event.csv")
file.exists("outputs/selected_event_summary.csv")





# SECTION 13: RECALCULATE FULL EVENT PRECIPITATION TOTALS
# Purpose:
# - Sum precipitation across every hourly record within each event window.
# - Include subthreshold precipitation hours inside an event.
# - Recalculate each event's maximum hourly precipitation.
# - Update event rankings without modifying source CSV files.

full_event_metrics <- lapply(
  seq_len(nrow(precip_event_candidates)),
  function(i) {
    
    event_start <- precip_event_candidates$event_start[i]
    event_end <- precip_event_candidates$event_end[i]
    
    event_hours <- precip_clean |>
      filter(
        time >= event_start,
        time <= event_end
      )
    
    tibble(
      event_id =
        precip_event_candidates$event_id[i],
      full_event_total_precip_mm =
        sum(event_hours$precip_mm, na.rm = TRUE),
      full_event_maximum_hourly_precip_mm =
        max(event_hours$precip_mm, na.rm = TRUE),
      full_event_maximum_precip_time =
        event_hours$time[
          which.max(event_hours$precip_mm)
        ]
    )
  }
) |>
  bind_rows()

event_discharge_checks <- event_discharge_checks |>
  rename(
    wet_hour_total_precip_mm = total_precip_mm,
    wet_hour_maximum_precip_mm = maximum_hourly_precip_mm
  ) |>
  left_join(
    full_event_metrics,
    by = "event_id"
  ) |>
  rename(
    total_precip_mm = full_event_total_precip_mm,
    maximum_hourly_precip_mm =
      full_event_maximum_hourly_precip_mm,
    maximum_precip_time =
      full_event_maximum_precip_time
  ) |>
  arrange(desc(total_precip_mm))

print(
  event_discharge_checks,
  n = 20,
  width = Inf
)


# SECTION 14: COMPARE 90-PERCENT AND 100-PERCENT
# DISCHARGE-COMPLETENESS FILTERS
# Purpose:
# - Compare the class minimum with a stricter animation-quality filter.
# - Keep the 90% rule documented.
# - Identify whether the largest qualifying event also has 100% coverage.

qualifying_events_90pct <- event_discharge_checks |>
  filter(
    peak_after_onset,
    peak_above_baseline,
    discharge_availability >= 0.90
  ) |>
  arrange(desc(total_precip_mm))

qualifying_events_100pct <- event_discharge_checks |>
  filter(
    peak_after_onset,
    peak_above_baseline,
    discharge_availability >= 1.00
  ) |>
  arrange(desc(total_precip_mm))

cat(
  "Number qualifying at 90%:",
  nrow(qualifying_events_90pct),
  "\n"
)

cat(
  "Number qualifying at 100%:",
  nrow(qualifying_events_100pct),
  "\n"
)

cat("\nLargest qualifying event at 90%:\n")
print(
  qualifying_events_90pct |>
    slice(1),
  width = Inf
)

cat("\nLargest qualifying event at 100%:\n")
print(
  qualifying_events_100pct |>
    slice(1),
  width = Inf
)


# SECTION 15: FINALIZE AND SAVE THE SELECTED EVENT
# Purpose:
# - Select the largest event with 100% event-hour discharge availability.
# - Rebuild the event window from the final selection.
# - Save the verified precipitation event to data/event.csv.
# - Save the event-selection metrics and documented assumptions.

selected_event <- qualifying_events_100pct |>
  slice(1)

selected_event_start <- selected_event$event_start
selected_event_end <- selected_event$event_end

inspection_start <-
  selected_event_start - hours(baseline_hours)

inspection_end <-
  selected_event_end + hours(post_event_response_hours)

event <- precip_clean |>
  filter(
    time >= selected_event_start,
    time <= selected_event_end
  ) |>
  select(
    time,
    precip_mm
  ) |>
  arrange(time)

selected_event_summary_final <- tibble(
  event_id = selected_event$event_id,
  event_start = selected_event_start,
  event_end = selected_event_end,
  event_duration_hours =
    as.numeric(
      difftime(
        selected_event_end,
        selected_event_start,
        units = "hours"
      )
    ) + 1,
  time_zone = "UTC",
  time_step_hours = 1,
  total_precip_mm = selected_event$total_precip_mm,
  maximum_hourly_precip_mm =
    selected_event$maximum_hourly_precip_mm,
  maximum_precip_time =
    selected_event$maximum_precip_time,
  baseline_method =
    "Median discharge during the 12 hours before event onset",
  baseline_flow_ft3s =
    selected_event$baseline_flow_ft3s,
  response_window_method =
    "Event start through 24 hours after event end",
  peak_discharge_ft3s =
    selected_event$peak_discharge_ft3s,
  peak_discharge_time =
    selected_event$peak_discharge_time,
  peak_after_onset =
    selected_event$peak_after_onset,
  peak_above_baseline =
    selected_event$peak_above_baseline,
  discharge_availability =
    selected_event$discharge_availability,
  discharge_completeness_rule =
    "100% of event hours with valid discharge observations"
)

write_csv(
  event,
  "data/event.csv"
)

write_csv(
  selected_event_summary_final,
  "outputs/selected_event_summary.csv"
)

print(
  selected_event_summary_final,
  width = Inf
)

file.exists("data/event.csv")
file.exists("outputs/selected_event_summary.csv")



# SECTION 16: INSPECT THE SAVED EVENT AND RAW DISCHARGE
# Purpose:
# - Reload the saved precipitation event.
# - Confirm its field names and structure.
# - Extract observed discharge during the same event period.
# - Inspect the irregular discharge observations before hourly alignment.
# - Avoid interpolation or modification at this stage.

event <- read_csv(
  "data/event.csv",
  show_col_types = FALSE
)

names(event)
glimpse(event)

event_discharge_raw <- discharge |>
  filter(
    time >= min(event$time),
    time <= max(event$time),
    !is.na(value)
  )

event_discharge_raw |>
  summarise(
    first_time = min(time),
    last_time = max(time),
    number_of_observations = n(),
    number_of_hours_with_data =
      n_distinct(floor_date(time, unit = "hour")),
    minimum_discharge_ft3s = min(value),
    maximum_discharge_ft3s = max(value)
  ) |>
  print(width = Inf)

event_discharge_raw |>
  mutate(
    hour = floor_date(time, unit = "hour")
  ) |>
  count(hour) |>
  summarise(
    minimum_observations_per_hour = min(n),
    median_observations_per_hour = median(n),
    maximum_observations_per_hour = max(n)
  ) |>
  print(width = Inf)



# SECTION 17: AGGREGATE OBSERVED DISCHARGE TO HOURLY VALUES
# Purpose:
# - Align irregular discharge observations with hourly precipitation.
# - Calculate the mean observed discharge within each UTC hour.
# - Convert discharge from ft^3/s to m^3/s.
# - Retain the number of source observations contributing to each hour.
# - Do not interpolate discharge values.

discharge_hourly <- event_discharge_raw |>
  mutate(
    time = floor_date(time, unit = "hour"),
    discharge_m3s_raw = value * 0.0283168466
  ) |>
  group_by(time) |>
  summarise(
    discharge_m3s = mean(
      discharge_m3s_raw,
      na.rm = TRUE
    ),
    discharge_observation_count = n(),
    .groups = "drop"
  )

event_with_discharge <- event |>
  left_join(
    discharge_hourly,
    by = "time"
  ) |>
  arrange(time)

print(
  event_with_discharge,
  n = 10,
  width = Inf
)

event_with_discharge |>
  summarise(
    number_of_rows = n(),
    missing_precipitation = sum(is.na(precip_mm)),
    missing_discharge = sum(is.na(discharge_m3s)),
    minimum_discharge_observation_count =
      min(discharge_observation_count, na.rm = TRUE),
    maximum_discharge_observation_count =
      max(discharge_observation_count, na.rm = TRUE)
  ) |>
  print(width = Inf)


# SECTION 18: SAVE THE COMBINED EVENT TABLE
# Purpose:
# - Save the verified hourly precipitation and discharge table.
# - Preserve the Phase 1 precipitation-only event file.
# - Create the main Phase 2 input table.

write_csv(
  event_with_discharge,
  "data/event_with_discharge.csv"
)

file.exists("data/event_with_discharge.csv")




# SECTION 19: VALIDATE THE COMBINED HOURLY EVENT TABLE
# Purpose:
# - Check duplicate timestamps.
# - Check for missing hourly timestamps.
# - Confirm time-zone metadata.
# - Confirm the final event table has the required fields.

duplicate_event_times <- event_with_discharge |>
  count(time) |>
  filter(n > 1)

expected_event_times <- seq(
  from = min(event_with_discharge$time),
  to = max(event_with_discharge$time),
  by = "1 hour"
)

missing_event_times <- setdiff(
  expected_event_times,
  event_with_discharge$time
)

event_table_check <- tibble(
  number_of_rows = nrow(event_with_discharge),
  duplicate_timestamp_count =
    nrow(duplicate_event_times),
  missing_timestamp_count =
    length(missing_event_times),
  missing_precipitation =
    sum(is.na(event_with_discharge$precip_mm)),
  missing_discharge =
    sum(is.na(event_with_discharge$discharge_m3s)),
  time_zone =
    attr(event_with_discharge$time, "tzone")
)

print(event_table_check, width = Inf)

names(event_with_discharge)



# SECTION 20: CREATE THE PRE-STORM, EVENT, AND POST-STORM CONTEXT
# Purpose:
# - Create a 12-hour pre-storm period.
# - Preserve the 32-hour selected event.
# - Create a 24-hour post-storm response period.
# - Aggregate observed discharge to hourly means.
# - Keep missing discharge values as NA rather than interpolating.

context_start <-
  selected_event_start - hours(baseline_hours)

context_end <-
  selected_event_end + hours(post_event_response_hours)

precipitation_context <- precip_clean |>
  filter(
    time >= context_start,
    time <= context_end
  ) |>
  select(
    time,
    precip_mm
  )

discharge_context_hourly <- discharge |>
  filter(
    time >= context_start,
    time <= context_end,
    !is.na(value)
  ) |>
  mutate(
    time = floor_date(time, unit = "hour"),
    discharge_m3s_raw = value * 0.0283168466
  ) |>
  group_by(time) |>
  summarise(
    discharge_m3s = mean(
      discharge_m3s_raw,
      na.rm = TRUE
    ),
    discharge_observation_count = n(),
    .groups = "drop"
  )

event_context <- precipitation_context |>
  left_join(
    discharge_context_hourly,
    by = "time"
  ) |>
  mutate(
    period = case_when(
      time < selected_event_start ~ "pre_storm",
      time <= selected_event_end ~ "storm_event",
      time > selected_event_end ~ "post_storm",
      TRUE ~ NA_character_
    )
  ) |>
  arrange(time)

event_context |>
  count(period) |>
  print(width = Inf)

event_context |>
  summarise(
    first_time = min(time),
    last_time = max(time),
    number_of_rows = n(),
    missing_precipitation =
      sum(is.na(precip_mm)),
    missing_discharge =
      sum(is.na(discharge_m3s)),
    pre_storm_rows =
      sum(period == "pre_storm"),
    storm_event_rows =
      sum(period == "storm_event"),
    post_storm_rows =
      sum(period == "post_storm")
  ) |>
  print(width = Inf)




# SECTION 21: LOCATE CONTEXTUAL DISCHARGE GAPS
# Purpose:
# - Identify the exact hours with missing discharge.
# - Classify each gap as pre-storm, storm-event, or post-storm.
# - Preserve missing values as NA.

context_discharge_gaps <- event_context |>
  filter(is.na(discharge_m3s)) |>
  select(
    time,
    period,
    precip_mm
  )

print(context_discharge_gaps, width = Inf)




# SECTION 22: PLOT PRECIPITATION CONTEXT
# Purpose:
# - Show precipitation before, during, and after the selected event.
# - Mark the storm-event start and end.

context_precipitation_plot <- ggplot(
  event_context,
  aes(x = time, y = precip_mm)
) +
  geom_col(fill = "steelblue") +
  geom_vline(
    xintercept = selected_event_start,
    linetype = "dashed",
    color = "darkgreen"
  ) +
  geom_vline(
    xintercept = selected_event_end,
    linetype = "dashed",
    color = "darkred"
  ) +
  scale_x_datetime(
    date_labels = "%b %d\n%H:%M",
    timezone = "UTC"
  ) +
  labs(
    title = "Precipitation Context for Selected Storm",
    subtitle = "Green and red lines mark event start and end",
    x = "Time (UTC)",
    y = "Precipitation (mm/hour)"
  ) +
  theme_minimal()

print(context_precipitation_plot)



# SECTION 23: PLOT DISCHARGE CONTEXT
# Purpose:
# - Show the observed hourly mean discharge across the context window.
# - Display missing discharge hours as gaps.
# - Mark the pre-storm baseline and storm-event boundaries.

context_discharge_plot <- ggplot(
  event_context,
  aes(x = time, y = discharge_m3s)
) +
  geom_line(color = "black") +
  geom_point(color = "black", size = 1.5) +
  geom_hline(
    yintercept =
      selected_event$baseline_flow_ft3s * 0.0283168466,
    linetype = "dashed",
    color = "orange"
  ) +
  geom_vline(
    xintercept = selected_event_start,
    linetype = "dashed",
    color = "darkgreen"
  ) +
  geom_vline(
    xintercept = selected_event_end,
    linetype = "dashed",
    color = "darkred"
  ) +
  scale_x_datetime(
    date_labels = "%b %d\n%H:%M",
    timezone = "UTC"
  ) +
  labs(
    title = "Observed Discharge Context for Selected Storm",
    subtitle = "Gaps represent missing discharge observations; no interpolation applied",
    x = "Time (UTC)",
    y = "Hourly mean discharge (m³/s)"
  ) +
  theme_minimal()

print(context_discharge_plot)







# SECTION 24: CHECK DISCHARGE COMPLETENESS THROUGH THE PEAK
# Purpose:
# - Check discharge coverage from precipitation onset through
#   the observed discharge peak for every candidate event.
# - Exclude candidates with gaps during the rising-limb period.
# - Keep the original 90% event rule and the stricter 100% event
#   completeness preference.
# - Do not modify data/event.csv at this stage.

response_peak_completeness <- lapply(
  seq_len(nrow(event_discharge_checks)),
  function(i) {
    
    event_start <-
      event_discharge_checks$event_start[i]
    
    peak_time <-
      event_discharge_checks$peak_discharge_time[i]
    
    if (is.na(peak_time)) {
      return(
        tibble(
          event_id =
            event_discharge_checks$event_id[i],
          expected_hours_through_peak = NA_real_,
          available_hours_through_peak = 0L,
          missing_hours_through_peak = NA_real_,
          discharge_availability_through_peak =
            NA_real_,
          complete_through_peak = FALSE
        )
      )
    }
    
    discharge_to_peak <- discharge |>
      filter(
        time >= event_start,
        time <= peak_time,
        !is.na(value)
      )
    
    peak_hour <- floor_date(
      peak_time,
      unit = "hour"
    )
    
    expected_hours_through_peak <-
      as.numeric(
        difftime(
          peak_hour,
          event_start,
          units = "hours"
        )
      ) + 1
    
    available_hours_through_peak <-
      discharge_to_peak |>
      mutate(
        hour = floor_date(time, unit = "hour")
      ) |>
      summarise(
        available_hours = n_distinct(hour)
      ) |>
      pull(available_hours)
    
    if (length(available_hours_through_peak) == 0) {
      available_hours_through_peak <- 0L
    }
    
    missing_hours_through_peak <-
      expected_hours_through_peak -
      available_hours_through_peak
    
    discharge_availability_through_peak <-
      available_hours_through_peak /
      expected_hours_through_peak
    
    tibble(
      event_id =
        event_discharge_checks$event_id[i],
      expected_hours_through_peak =
        expected_hours_through_peak,
      available_hours_through_peak =
        available_hours_through_peak,
      missing_hours_through_peak =
        missing_hours_through_peak,
      discharge_availability_through_peak =
        discharge_availability_through_peak,
      complete_through_peak =
        discharge_availability_through_peak >= 1
    )
  }
) |>
  bind_rows()

event_selection_checks <- event_discharge_checks |>
  left_join(
    response_peak_completeness,
    by = "event_id"
  )

qualifying_events_complete_through_peak <-
  event_selection_checks |>
  filter(
    peak_after_onset,
    peak_above_baseline,
    discharge_availability >= 1,
    complete_through_peak
  ) |>
  arrange(desc(total_precip_mm))

cat(
  "Events complete through the observed peak:",
  nrow(qualifying_events_complete_through_peak),
  "\n"
)

print(
  qualifying_events_complete_through_peak,
  n = 20,
  width = Inf
)


# SECTION 25: INSPECT THE REPLACEMENT EVENT CANDIDATE
# Purpose:
# - Select the largest event complete through its observed peak.
# - Create a 12-hour pre-storm and 24-hour post-storm context.
# - Aggregate observed discharge to hourly means.
# - Check for contextual discharge gaps.
# - Plot the replacement candidate before saving it.

selected_event <-
  qualifying_events_complete_through_peak |>
  slice(1)

selected_event_start <- selected_event$event_start
selected_event_end <- selected_event$event_end
selected_peak_time <- selected_event$peak_discharge_time

candidate_context_start <-
  selected_event_start - hours(baseline_hours)

candidate_context_end <-
  selected_event_end + hours(post_event_response_hours)

candidate_precipitation <- precip_clean |>
  filter(
    time >= candidate_context_start,
    time <= candidate_context_end
  ) |>
  select(
    time,
    precip_mm
  )

candidate_discharge_hourly <- discharge |>
  filter(
    time >= candidate_context_start,
    time <= candidate_context_end,
    !is.na(value)
  ) |>
  mutate(
    time = floor_date(time, unit = "hour"),
    discharge_m3s_raw = value * 0.0283168466
  ) |>
  group_by(time) |>
  summarise(
    discharge_m3s = mean(
      discharge_m3s_raw,
      na.rm = TRUE
    ),
    discharge_observation_count = n(),
    .groups = "drop"
  )

candidate_context <- candidate_precipitation |>
  left_join(
    candidate_discharge_hourly,
    by = "time"
  ) |>
  mutate(
    period = case_when(
      time < selected_event_start ~ "pre_storm",
      time <= selected_event_end ~ "storm_event",
      TRUE ~ "post_storm"
    )
  ) |>
  arrange(time)

candidate_context_summary <- candidate_context |>
  summarise(
    first_time = min(time),
    last_time = max(time),
    number_of_rows = n(),
    missing_precipitation =
      sum(is.na(precip_mm)),
    missing_discharge =
      sum(is.na(discharge_m3s)),
    pre_storm_rows =
      sum(period == "pre_storm"),
    storm_event_rows =
      sum(period == "storm_event"),
    post_storm_rows =
      sum(period == "post_storm")
  )

print(selected_event, width = Inf)
print(candidate_context_summary, width = Inf)

candidate_context |>
  filter(is.na(discharge_m3s)) |>
  select(time, period, precip_mm) |>
  print(width = Inf)



# SECTION 26: PLOT REPLACEMENT EVENT PRECIPITATION
# Purpose:
# - Display precipitation before, during, and after the candidate event.
# - Mark event start and event end.

candidate_precipitation_plot <- ggplot(
  candidate_context,
  aes(x = time, y = precip_mm)
) +
  geom_col(fill = "steelblue") +
  geom_vline(
    xintercept = selected_event_start,
    linetype = "dashed",
    color = "darkgreen"
  ) +
  geom_vline(
    xintercept = selected_event_end,
    linetype = "dashed",
    color = "darkred"
  ) +
  scale_x_datetime(
    date_labels = "%b %d\n%H:%M",
    timezone = "UTC"
  ) +
  labs(
    title = "Replacement Candidate Precipitation",
    subtitle = "Green and red lines mark event start and end",
    x = "Time (UTC)",
    y = "Precipitation (mm/hour)"
  ) +
  theme_minimal()

print(candidate_precipitation_plot)



# SECTION 27: PLOT REPLACEMENT EVENT DISCHARGE
# Purpose:
# - Display observed hourly mean discharge across the context window.
# - Mark the pre-storm baseline and event boundaries.
# - Mark the observed peak discharge time.

candidate_peak_point <- discharge |>
  filter(
    time == selected_peak_time,
    !is.na(value)
  ) |>
  mutate(
    discharge_m3s = value * 0.0283168466
  )

candidate_discharge_plot <- ggplot(
  candidate_context,
  aes(x = time, y = discharge_m3s)
) +
  geom_line(color = "black") +
  geom_point(color = "black", size = 1.5) +
  geom_hline(
    yintercept =
      selected_event$baseline_flow_ft3s * 0.0283168466,
    linetype = "dashed",
    color = "orange"
  ) +
  geom_vline(
    xintercept = selected_event_start,
    linetype = "dashed",
    color = "darkgreen"
  ) +
  geom_vline(
    xintercept = selected_event_end,
    linetype = "dashed",
    color = "darkred"
  ) +
  geom_vline(
    xintercept = selected_peak_time,
    linetype = "dotted",
    color = "red"
  ) +
  geom_point(
    data = candidate_peak_point,
    aes(x = time, y = discharge_m3s),
    color = "red",
    size = 3
  ) +
  scale_x_datetime(
    date_labels = "%b %d\n%H:%M",
    timezone = "UTC"
  ) +
  labs(
    title = "Replacement Candidate Discharge Response",
    subtitle = "Red marker indicates the observed peak discharge",
    x = "Time (UTC)",
    y = "Observed discharge (m³/s)"
  ) +
  theme_minimal()

print(candidate_discharge_plot)



# SECTION 28: SAVE THE FINAL VERIFIED EVENT
# Purpose:
# - Set event 24 as the final selected storm.
# - Save the precipitation-only event table.
# - Save the combined hourly precipitation/discharge table.
# - Save the complete pre-storm, event, and post-storm context.
# - Record the stricter rising-limb completeness criterion.

event_with_discharge <- candidate_context |>
  filter(
    period == "storm_event"
  ) |>
  select(
    time,
    precip_mm,
    discharge_m3s,
    discharge_observation_count
  ) |>
  arrange(time)

event <- event_with_discharge |>
  select(
    time,
    precip_mm
  )

event_context <- candidate_context

selected_event_summary_final <- tibble(
  event_id = selected_event$event_id,
  event_start = selected_event$event_start,
  event_end = selected_event$event_end,
  event_duration_hours =
    as.numeric(
      difftime(
        selected_event$event_end,
        selected_event$event_start,
        units = "hours"
      )
    ) + 1,
  time_zone = "UTC",
  time_step_hours = 1,
  total_precip_mm = selected_event$total_precip_mm,
  maximum_hourly_precip_mm =
    selected_event$maximum_hourly_precip_mm,
  maximum_precip_time =
    selected_event$maximum_precip_time,
  baseline_method =
    "Median discharge during the 12 hours before event onset",
  baseline_flow_ft3s =
    selected_event$baseline_flow_ft3s,
  response_window_method =
    "Event start through 24 hours after event end",
  peak_discharge_ft3s =
    selected_event$peak_discharge_ft3s,
  peak_discharge_time =
    selected_event$peak_discharge_time,
  peak_after_onset =
    selected_event$peak_after_onset,
  peak_above_baseline =
    selected_event$peak_above_baseline,
  event_discharge_availability =
    selected_event$discharge_availability,
  discharge_availability_through_peak =
    selected_event$discharge_availability_through_peak,
  complete_through_peak =
    selected_event$complete_through_peak,
  context_missing_discharge =
    sum(is.na(event_context$discharge_m3s)),
  discharge_completeness_rule =
    "No missing hourly discharge from event onset through observed peak"
)

write_csv(
  event,
  "data/event.csv"
)

write_csv(
  event_with_discharge,
  "data/event_with_discharge.csv"
)

write_csv(
  event_context,
  "data/event_context.csv"
)

write_csv(
  selected_event_summary_final,
  "outputs/selected_event_summary.csv"
)

print(
  selected_event_summary_final,
  width = Inf
)

file.exists("data/event.csv")
file.exists("data/event_with_discharge.csv")
file.exists("data/event_context.csv")
file.exists("outputs/selected_event_summary.csv")

# SECTION A1: IMPORT THE ARCGIS ATTRIBUTE-TABLE EXPORT
# Purpose:
# - Select the exported Excel workbook.
# - List its worksheets.
# - Import the first worksheet for inspection only.
# - Do not modify the workbook or ArcGIS network.

library(readxl)
library(dplyr)

network_excel_path <- file.choose()

network_sheets <- excel_sheets(network_excel_path)

print(network_sheets)

network_table <- read_excel(
  network_excel_path,
  sheet = network_sheets[1]
)

names(network_table)
glimpse(network_table)

tibble(
  number_of_reaches = nrow(network_table),
  number_of_fields = ncol(network_table)
) |>
  print(width = Inf)
# SECTION A2: INSPECT NETWORK FIELD VALUES
# Purpose:
# - Display the unique values of likely order or code fields.
# - Help identify the Strahler stream-order field.
# - Do not assume a field meaning from its name alone.

candidate_fields <- names(network_table)[
  grepl(
    "order|stream|grid|code|strahler",
    names(network_table),
    ignore.case = TRUE
  )
]

print(candidate_fields)

for (field_name in candidate_fields) {
  cat("\nField:", field_name, "\n")
  print(unique(network_table[[field_name]]))
}
# SECTION A3: VALIDATE REACH IDS AND CONNECTIVITY FIELDS
# Purpose:
# - Check whether arcid is unique.
# - Check whether node fields contain missing values.
# - Check for self-loops and duplicate reach connections.
# - Summarise the candidate stream-order field.

network_table |>
  summarise(
    number_of_reaches = n(),
    unique_arcid = n_distinct(arcid),
    duplicate_arcid_count =
      n() - n_distinct(arcid),
    missing_arcid = sum(is.na(arcid)),
    missing_from_node = sum(is.na(from_node)),
    missing_to_node = sum(is.na(to_node)),
    self_loop_count =
      sum(from_node == to_node, na.rm = TRUE)
  ) |>
  print(width = Inf)

network_table |>
  count(grid_code, sort = TRUE) |>
  print(width = Inf)

network_table |>
  count(from_node, to_node, name = "reach_count") |>
  filter(reach_count > 1) |>
  print(n = 20, width = Inf)


# SECTION A5: VERIFY THE GEODATABASE ATTRIBUTE EXPORT
# Purpose:
# - Import the exported geodatabase attribute table.
# - Confirm exact field names.
# - Verify reach identifiers and connectivity fields.
# - Verify Strahler-order completeness.
# - Inspect the calculated reach-length range.
# - Do not modify the Excel file or ArcGIS feature class.

library(readxl)
library(dplyr)

gdb_export_path <- file.choose()

gdb_network_table <- read_excel(
  gdb_export_path,
  sheet = 1
)

names(gdb_network_table)
glimpse(gdb_network_table)

gdb_network_table |>
  summarise(
    number_of_reaches = n(),
    number_of_fields = ncol(gdb_network_table),
    unique_reach_id = n_distinct(reach_id),
    duplicate_reach_id_count =
      n() - n_distinct(reach_id),
    missing_reach_id =
      sum(is.na(reach_id)),
    missing_from_node =
      sum(is.na(from_node)),
    missing_to_node =
      sum(is.na(to_node)),
    missing_strahler_order =
      sum(is.na(strahler_order)),
    minimum_strahler_order =
      min(strahler_order, na.rm = TRUE),
    maximum_strahler_order =
      max(strahler_order, na.rm = TRUE),
    missing_length_m =
      sum(is.na(length_m)),
    minimum_length_m =
      min(length_m, na.rm = TRUE),
    maximum_length_m =
      max(length_m, na.rm = TRUE)
  ) |>
  print(width = Inf)
# SECTION A6: VERIFY CALCULATED REACH LENGTHS
# Purpose:
# - Confirm that length_m was populated in ArcGIS Pro.
# - Check for missing, zero, or negative reach lengths.
# - Report the reach-length range.

gdb_network_table_updated <- read_excel(
  file.choose(),
  sheet = 1
)


gdb_network_table_updated |>
  summarise(
    number_of_reaches = n(),
    missing_length_m =
      sum(is.na(length_m)),
    zero_length_m =
      sum(length_m == 0, na.rm = TRUE),
    negative_length_m =
      sum(length_m < 0, na.rm = TRUE),
    minimum_length_m =
      min(length_m, na.rm = TRUE),
    maximum_length_m =
      max(length_m, na.rm = TRUE)
  ) |>
  print(width = Inf)



# SECTION A7: VALIDATE DIRECTED REACH SLOPES
# Purpose:
# - Check missing, negative, zero, and extreme slope values.
# - Verify that slope_pct equals slope_dec multiplied by 100.
# - Identify reaches requiring investigation.

library(readxl)
library(dplyr)

final_network_path <- file.choose()

final_network_table <- read_excel(
  final_network_path,
  sheet = 1
)

slope_check <- final_network_table |>
  summarise(
    number_of_reaches = n(),
    missing_slope_dec =
      sum(is.na(slope_dec)),
    missing_slope_pct =
      sum(is.na(slope_pct)),
    negative_slope_dec =
      sum(slope_dec < 0, na.rm = TRUE),
    zero_slope_dec =
      sum(slope_dec == 0, na.rm = TRUE),
    minimum_slope_dec =
      min(slope_dec, na.rm = TRUE),
    maximum_slope_dec =
      max(slope_dec, na.rm = TRUE),
    minimum_slope_pct =
      min(slope_pct, na.rm = TRUE),
    maximum_slope_pct =
      max(slope_pct, na.rm = TRUE),
    maximum_conversion_difference =
      max(
        abs(slope_pct - slope_dec * 100),
        na.rm = TRUE
      )
  )

print(slope_check, width = Inf)



# SECTION A8: INVESTIGATE ZERO-SLOPE REACHES
# Purpose:
# - Identify reaches with zero directed slope.
# - Check their orders, lengths, and endpoint elevations.

zero_slope_reaches <- final_network_table |>
  filter(slope_dec == 0) |>
  select(
    reach_id,
    from_node,
    to_node,
    strahler_order,
    length_m,
    elev_up_m,
    elev_dn_m,
    slope_dec,
    slope_pct
  )

zero_slope_reaches |>
  count(strahler_order, sort = TRUE) |>
  print(width = Inf)

zero_slope_reaches |>
  summarise(
    number_of_zero_slope_reaches = n(),
    minimum_length_m = min(length_m, na.rm = TRUE),
    maximum_length_m = max(length_m, na.rm = TRUE),
    minimum_elev_up_m = min(elev_up_m, na.rm = TRUE),
    maximum_elev_up_m = max(elev_up_m, na.rm = TRUE)
  ) |>
  print(width = Inf)

print(
  zero_slope_reaches,
  n = 20,
  width = Inf
)



# SECTION A9: INVESTIGATE EXTREME SLOPES
# Purpose:
# - Identify reaches with the largest directed slopes.
# - Compare length and endpoint-elevation differences.
# - Determine whether extreme values occur on short reaches.

extreme_slope_reaches <- final_network_table |>
  mutate(
    elevation_difference_m =
      elev_up_m - elev_dn_m,
    absolute_slope_dec =
      abs(slope_dec)
  ) |>
  arrange(desc(absolute_slope_dec)) |>
  select(
    reach_id,
    from_node,
    to_node,
    strahler_order,
    length_m,
    elev_up_m,
    elev_dn_m,
    elevation_difference_m,
    slope_dec,
    slope_pct
  )

print(
  extreme_slope_reaches,
  n = 20,
  width = Inf
)


# SECTION A10: SUMMARISE SLOPE QA FLAGS
# Purpose:
# - Count high-slope reaches for ArcGIS review.
# - Summarise zero-slope reaches.
# - Preserve all calculated values.

final_network_table |>
  summarise(
    reaches_slope_pct_at_least_100 =
      sum(slope_pct >= 100, na.rm = TRUE),
    zero_slope_reaches =
      sum(slope_dec == 0, na.rm = TRUE),
    reaches_slope_pct_at_least_50 =
      sum(slope_pct >= 50, na.rm = TRUE)
  ) |>
  print(width = Inf)


# SECTION A11: IMPORT AND VALIDATE THE FINAL NETWORK
# Purpose:
# - Read the finalized GeoPackage with sf.
# - Confirm available layers.
# - Verify CRS, geometry type, feature count, and required fields.
# - Do not modify the GeoPackage.

library(sf)
library(dplyr)

network_gpkg <-
  "C:/ArcGIS_Projects/Salt_Creek_Synthetic_Streams_Project/Salt_Creek_Synthetic_Network.gpkg"

network_layers <- st_layers(network_gpkg)

print(network_layers)

network <- st_read(
  network_gpkg,
  layer = network_layers$name[1],
  quiet = FALSE
)

print(st_crs(network))
print(st_geometry_type(network))
print(st_is_valid(network) |> table())

tibble(
  number_of_reaches = nrow(network),
  number_of_fields = ncol(network) - 1
) |>
  print(width = Inf)

names(network)
    


# SECTION A12: VERIFY NETWORK DATA-CONTRACT FIELDS
# Purpose:
# - Confirm required fields.
# - Avoid width = Inf printing errors.
# - Check missing values in the required network fields.

required_network_fields <- c(
  "reach_id",
  "from_node",
  "to_node",
  "strahler_order",
  "length_m",
  "elev_up_m",
  "elev_dn_m",
  "slope_dec",
  "slope_pct"
)

missing_required_fields <- setdiff(
  required_network_fields,
  names(network)
)

print(missing_required_fields)

network_field_check <- network |>
  st_drop_geometry() |>
  summarise(
    missing_reach_id = sum(is.na(reach_id)),
    missing_from_node = sum(is.na(from_node)),
    missing_to_node = sum(is.na(to_node)),
    missing_strahler_order = sum(is.na(strahler_order)),
    missing_length_m = sum(is.na(length_m)),
    missing_elev_up_m = sum(is.na(elev_up_m)),
    missing_elev_dn_m = sum(is.na(elev_dn_m)),
    missing_slope_dec = sum(is.na(slope_dec)),
    missing_slope_pct = sum(is.na(slope_pct))
  )

print(network_field_check)



# SECTION A13: CREATE THE ROUTING NETWORK OBJECT
# Purpose:
# - Keep only the required network data-contract fields.
# - Preserve the GeoPackage source unchanged.
# - Remove duplicate join-artifact fields from the R working object.

network_contract <- network |>
  select(all_of(required_network_fields))

print(names(network_contract))
print(nrow(network_contract))
print(st_crs(network_contract))
  


# SECTION A14: VALIDATE DIRECTED NETWORK CONNECTIVITY
# Purpose:
# - Check reach IDs and node fields.
# - Identify headwater reaches.
# - Identify terminal reaches.
# - Detect self-loops and duplicate directed edges.
# - Preserve the ArcGIS-derived network direction.

network_edges <- network_contract |>
  st_drop_geometry() |>
  tibble::as_tibble()

from_nodes <- unique(network_edges$from_node)
to_nodes <- unique(network_edges$to_node)

headwater_reaches <- network_edges |>
  filter(
    !from_node %in% to_nodes
  ) |>
  select(
    reach_id,
    from_node,
    to_node,
    strahler_order,
    length_m
  )

terminal_reaches <- network_edges |>
  filter(
    !to_node %in% from_nodes
  ) |>
  select(
    reach_id,
    from_node,
    to_node,
    strahler_order,
    length_m
  )

connectivity_check <- tibble(
  number_of_reaches = nrow(network_edges),
  unique_reach_ids =
    n_distinct(network_edges$reach_id),
  duplicate_reach_id_count =
    nrow(network_edges) -
    n_distinct(network_edges$reach_id),
  missing_from_node =
    sum(is.na(network_edges$from_node)),
  missing_to_node =
    sum(is.na(network_edges$to_node)),
  self_loop_count =
    sum(
      network_edges$from_node ==
        network_edges$to_node,
      na.rm = TRUE
    ),
  duplicate_directed_edge_count =
    network_edges |>
    count(from_node, to_node) |>
    summarise(
      duplicates = sum(n > 1)
    ) |>
    pull(duplicates),
  number_of_headwater_reaches =
    nrow(headwater_reaches),
  number_of_terminal_reaches =
    nrow(terminal_reaches)
)

print(connectivity_check)

cat("\nHeadwater reaches:\n")
print(headwater_reaches, n = 20, width = 100)

cat("\nTerminal reaches:\n")
print(terminal_reaches, n = 20, width = 100)

gage_reach_id <- terminal_reaches$reach_id




# SECTION 29: CALCULATE THE BASIN-WIDE RUNOFF COEFFICIENT
# Purpose:
# - Calculate direct runoff volume from observed discharge.
# - Subtract the documented 12-hour pre-storm baseline flow.
# - Convert precipitation depth to basin precipitation volume.
# - Calculate one basin-wide event runoff coefficient.
# - Treat the coefficient as calculated, not observed.

basin_area_km2 <- 221.998716
basin_area_m2 <- basin_area_km2 * 1e6

cubic_feet_to_cubic_meters <- 0.0283168466
seconds_per_hour <- 3600

baseflow_m3s <-
  selected_event$baseline_flow_ft3s *
  cubic_feet_to_cubic_meters

response_start <- selected_event$event_start
response_end <-
  selected_event$event_end +
  hours(post_event_response_hours)

response_data <- event_context |>
  filter(
    time >= response_start,
    time <= response_end
  ) |>
  mutate(
    direct_runoff_m3s =
      pmax(
        discharge_m3s - baseflow_m3s,
        0
      ),
    direct_runoff_volume_m3 =
      direct_runoff_m3s *
      seconds_per_hour
  )

total_precipitation_mm <- event |>
  summarise(
    total_precipitation_mm =
      sum(precip_mm, na.rm = TRUE)
  ) |>
  pull(total_precipitation_mm)

precipitation_volume_m3 <-
  (total_precipitation_mm / 1000) *
  basin_area_m2

direct_runoff_volume_m3 <-
  sum(
    response_data$direct_runoff_volume_m3,
    na.rm = TRUE
  )

runoff_coefficient <-
  direct_runoff_volume_m3 /
  precipitation_volume_m3

runoff_coefficient_summary <- tibble(
  basin_area_km2 = basin_area_km2,
  basin_area_m2 = basin_area_m2,
  total_precipitation_mm =
    total_precipitation_mm,
  precipitation_volume_m3 =
    precipitation_volume_m3,
  baseline_flow_m3s =
    baseflow_m3s,
  direct_runoff_volume_m3 =
    direct_runoff_volume_m3,
  runoff_coefficient =
    runoff_coefficient,
  response_start = response_start,
  response_end = response_end,
  response_hours = nrow(response_data),
  missing_response_discharge =
    sum(is.na(response_data$discharge_m3s))
)

print(
  runoff_coefficient_summary,
  width = Inf
)




# SECTION 30: VALIDATE THE CALCULATED RUNOFF COEFFICIENT
# Purpose:
# - Confirm that the coefficient is nonnegative.
# - Check whether it is less than or equal to one.
# - Identify possible unit or time-window problems.

runoff_coefficient_summary |>
  mutate(
    coefficient_nonnegative =
      runoff_coefficient >= 0,
    coefficient_not_greater_than_one =
      runoff_coefficient <= 1
  ) |>
  print(width = Inf)



# SECTION 31: CALCULATE HOURLY EFFECTIVE PRECIPITATION
# Purpose:
# - Apply the single basin-wide runoff coefficient.
# - Calculate effective precipitation for every event hour.
# - Preserve observed precipitation as a separate field.
# - Do not introduce infiltration or other loss methods.

event_with_effective_precipitation <-
  event_with_discharge |>
  mutate(
    effective_precipitation_mm =
      runoff_coefficient * precip_mm
  )

print(
  event_with_effective_precipitation,
  width = Inf
)
# SECTION 32: VALIDATE EFFECTIVE PRECIPITATION
# Purpose:
# - Confirm effective precipitation is nonnegative.
# - Confirm it does not exceed observed precipitation.
# - Calculate event-level effective-precipitation metrics.

effective_precipitation_check <-
  event_with_effective_precipitation |>
  summarise(
    number_of_rows = n(),
    missing_effective_precipitation =
      sum(is.na(effective_precipitation_mm)),
    negative_effective_precipitation =
      sum(
        effective_precipitation_mm < 0,
        na.rm = TRUE
      ),
    exceeds_observed_precipitation =
      sum(
        effective_precipitation_mm > precip_mm,
        na.rm = TRUE
      ),
    total_precipitation_mm =
      sum(precip_mm, na.rm = TRUE),
    total_effective_precipitation_mm =
      sum(
        effective_precipitation_mm,
        na.rm = TRUE
      ),
    maximum_effective_precipitation_mm =
      max(
        effective_precipitation_mm,
        na.rm = TRUE
      ),
    maximum_effective_precipitation_time =
      time[
        which.max(effective_precipitation_mm)
      ]
  )

print(
  effective_precipitation_check,
  width = Inf
)


# SECTION 33: SAVE EFFECTIVE-PRECIPITATION RESULTS
# Purpose:
# - Save the event table with calculated effective precipitation.
# - Preserve the distinction between observed and calculated fields.

write_csv(
  event_with_effective_precipitation,
  "data/event_with_effective_precipitation.csv"
)

file.exists(
  "data/event_with_effective_precipitation.csv"
)



# SECTION A15: CALCULATE THE LONGEST DIRECTED NETWORK PATH
# Purpose:
# - Build a directed graph from from_node to to_node.
# - Confirm the network is acyclic.
# - Identify headwater and terminal nodes.
# - Calculate the longest cumulative path length in meters.
# - Do not calculate travel time yet.

library(igraph)
library(tibble)

network_edges <- network_contract |>
  st_drop_geometry() |>
  tibble::as_tibble() |>
  transmute(
    from = as.character(from_node),
    to = as.character(to_node),
    reach_id = as.character(reach_id),
    length_m = as.numeric(length_m)
  )

network_graph <- graph_from_data_frame(
  network_edges,
  directed = TRUE
)

headwater_nodes <- setdiff(
  unique(network_edges$from),
  unique(network_edges$to)
)

terminal_nodes <- setdiff(
  unique(network_edges$to),
  unique(network_edges$from)
)

network_is_dag <- is_dag(network_graph)

print(network_is_dag)
print(headwater_nodes)
print(terminal_nodes)

if (!network_is_dag) {
  stop(
    "The network contains a directed cycle; inspect connectivity before routing."
  )
}

topological_nodes <- as_ids(
  topo_sort(
    network_graph,
    mode = "out"
  )
)

cumulative_length_m <- setNames(
  rep(-Inf, vcount(network_graph)),
  V(network_graph)$name
)

# SECTION A15B: CALCULATE CUMULATIVE PATH LENGTHS
# Purpose:
# - Use the already verified topological order.
# - Process the edge table directly instead of repeatedly
#   querying the igraph object.
# - Calculate the longest directed path efficiently.

all_nodes <- unique(
  c(
    network_edges$from,
    network_edges$to
  )
)

cumulative_length_m <- setNames(
  rep(-Inf, length(all_nodes)),
  all_nodes
)

cumulative_length_m[headwater_nodes] <- 0

edge_order <- order(
  match(
    network_edges$from,
    topological_nodes
  ),
  na.last = NA
)

edges_topological <- network_edges[
  edge_order,
]

for (i in seq_len(nrow(edges_topological))) {
  
  from_node_current <-
    edges_topological$from[i]
  
  to_node_current <-
    edges_topological$to[i]
  
  upstream_length <-
    cumulative_length_m[[from_node_current]]
  
  if (!is.finite(upstream_length)) {
    next
  }
  
  candidate_length <-
    upstream_length +
    edges_topological$length_m[i]
  
  current_downstream_length <-
    cumulative_length_m[[to_node_current]]
  
  if (
    !is.finite(current_downstream_length) ||
    candidate_length > current_downstream_length
  ) {
    cumulative_length_m[[to_node_current]] <-
      candidate_length
  }
  
  if (i %% 5000 == 0) {
    message(
      "Processed ",
      i,
      " of ",
      nrow(edges_topological),
      " reaches"
    )
  }
}

longest_network_path_m <-
  max(
    cumulative_length_m[terminal_nodes],
    na.rm = TRUE
  )

longest_network_path_km <-
  longest_network_path_m / 1000

network_path_summary <- tibble(
  network_is_dag = network_is_dag,
  number_of_headwater_nodes =
    length(headwater_nodes),
  number_of_terminal_nodes =
    length(terminal_nodes),
  terminal_node =
    terminal_nodes[1],
  longest_network_path_m =
    longest_network_path_m,
  longest_network_path_km =
    longest_network_path_km
)

print(network_path_summary, width = Inf)



# SECTION A16: DERIVE THE EFFECTIVE TRAVEL-TIME COEFFICIENT
# Purpose:
# - Derive the maximum effective-precipitation time directly
#   from the saved effective-precipitation table.
# - Calculate the observed rainfall-to-discharge lag.
# - Calibrate one watershed-level alpha value.
# - Calculate reach-level effective travel times.
#
# Important:
# - alpha is an effective model coefficient.
# - It is not a measured water velocity.

maximum_effective_precipitation_time <-
  event_with_effective_precipitation$time[
    which.max(
      event_with_effective_precipitation$
        effective_precipitation_mm
    )
  ]

peak_observed_discharge_time <-
  selected_event_summary_final$
  peak_discharge_time[[1]]

rainfall_to_discharge_lag_hr <- as.numeric(
  difftime(
    peak_observed_discharge_time,
    maximum_effective_precipitation_time,
    units = "hours"
  )
)

alpha_hr_per_m <-
  rainfall_to_discharge_lag_hr /
  network_path_summary$longest_network_path_m

network_with_travel_time <- network_contract |>
  mutate(
    travel_time_hr =
      alpha_hr_per_m * length_m
  )

longest_path_travel_time_hr <-
  alpha_hr_per_m *
  network_path_summary$longest_network_path_m

travel_time_summary <- tibble(
  lag_definition =
    "Maximum effective precipitation to peak observed discharge",
  maximum_effective_precipitation_time =
    maximum_effective_precipitation_time,
  peak_observed_discharge_time =
    peak_observed_discharge_time,
  rainfall_to_discharge_lag_hr =
    rainfall_to_discharge_lag_hr,
  longest_network_path_m =
    network_path_summary$longest_network_path_m,
  longest_network_path_km =
    network_path_summary$longest_network_path_km,
  alpha_hr_per_m =
    alpha_hr_per_m,
  alpha_hr_per_km =
    alpha_hr_per_m * 1000,
  longest_path_travel_time_hr =
    longest_path_travel_time_hr,
  minimum_reach_travel_time_hr =
    min(
      network_with_travel_time$travel_time_hr,
      na.rm = TRUE
    ),
  maximum_reach_travel_time_hr =
    max(
      network_with_travel_time$travel_time_hr,
      na.rm = TRUE
    )
)

print(travel_time_summary, width = Inf)



# SECTION A17: SAVE THE TRAVEL-TIME ASSUMPTION
# Purpose:
# - Preserve the effective travel-time coefficient and definition.

write_csv(
  travel_time_summary,
  "outputs/travel_time_assumption.csv"
)

file.exists(
  "outputs/travel_time_assumption.csv"
)




# SECTION A18: CALCULATE CUMULATIVE REACH TRAVEL TIMES
# Purpose:
# - Process reaches from upstream to downstream.
# - Calculate cumulative travel time for every reach.
# - Use the maximum upstream cumulative time at junctions.
# - Identify headwater reaches and the gage-directed terminal reach.

reach_edges <- network_with_travel_time |>
  st_drop_geometry() |>
  tibble::as_tibble() |>
  transmute(
    reach_id = as.character(reach_id),
    from = as.character(from_node),
    to = as.character(to_node),
    length_m = as.numeric(length_m),
    travel_time_hr = as.numeric(travel_time_hr)
  )

edge_order <- order(
  match(
    reach_edges$from,
    topological_nodes
  ),
  na.last = NA
)

reach_edges_topological <-
  reach_edges[edge_order, ]

all_nodes <- unique(
  c(
    reach_edges$from,
    reach_edges$to
  )
)

cumulative_node_time_hr <- setNames(
  rep(-Inf, length(all_nodes)),
  all_nodes
)

cumulative_node_time_hr[headwater_nodes] <- 0

cumulative_reach_time_hr <- setNames(
  rep(NA_real_, nrow(reach_edges_topological)),
  reach_edges_topological$reach_id
)

for (i in seq_len(nrow(reach_edges_topological))) {
  
  current_reach_id <-
    reach_edges_topological$reach_id[i]
  
  current_from_node <-
    reach_edges_topological$from[i]
  
  current_to_node <-
    reach_edges_topological$to[i]
  
  upstream_cumulative_time <-
    cumulative_node_time_hr[[current_from_node]]
  
  if (!is.finite(upstream_cumulative_time)) {
    stop(
      paste(
        "No cumulative time available at upstream node",
        current_from_node,
        "for reach",
        current_reach_id
      )
    )
  }
  
  current_cumulative_time <-
    upstream_cumulative_time +
    reach_edges_topological$travel_time_hr[i]
  
  cumulative_reach_time_hr[[current_reach_id]] <-
    current_cumulative_time
  
  current_downstream_time <-
    cumulative_node_time_hr[[current_to_node]]
  
  if (
    !is.finite(current_downstream_time) ||
    current_cumulative_time > current_downstream_time
  ) {
    cumulative_node_time_hr[[current_to_node]] <-
      current_cumulative_time
  }
}

network_routing <- network_with_travel_time |>
  mutate(
    cumulative_travel_time_hr =
      unname(
        cumulative_reach_time_hr[
          as.character(reach_id)
        ]
      ),
    headwater_reach =
      as.character(from_node) %in% headwater_nodes,
    gage_reach =
      reach_id == gage_reach_id
  )

cumulative_time_check <- network_routing |>
  st_drop_geometry() |>
  summarise(
    number_of_reaches = n(),
    missing_cumulative_time =
      sum(is.na(cumulative_travel_time_hr)),
    minimum_cumulative_time_hr =
      min(cumulative_travel_time_hr, na.rm = TRUE),
    maximum_cumulative_time_hr =
      max(cumulative_travel_time_hr, na.rm = TRUE),
    number_of_headwater_reaches =
      sum(headwater_reach),
    number_of_gage_reaches =
      sum(gage_reach)
  )

print(cumulative_time_check, width = Inf)

print(
  network_routing |>
    st_drop_geometry() |>
    filter(gage_reach) |>
    select(
      reach_id,
      from_node,
      to_node,
      length_m,
      travel_time_hr,
      cumulative_travel_time_hr
    ),
  width = Inf
)


# SECTION A18B: PRINT CUMULATIVE TRAVEL-TIME CHECKS
# Purpose:
# - Convert summary data frames to tibbles before printing.
# - Avoid the invalid printing-width error.
# - Confirm cumulative travel times and the gage reach.

cumulative_time_check_tibble <-
  tibble::as_tibble(cumulative_time_check)

print(
  cumulative_time_check_tibble,
  width = 100
)

gage_reach_check <- network_routing |>
  st_drop_geometry() |>
  filter(gage_reach) |>
  select(
    reach_id,
    from_node,
    to_node,
    length_m,
    travel_time_hr,
    cumulative_travel_time_hr
  ) |>
  tibble::as_tibble()

print(
  gage_reach_check,
  width = 100
)


# SECTION A19: CREATE THE HOURLY PULSE DISPLAY GRID
# Purpose:
# - Create one hourly display time for every reach.
# - Extend the display through the longest network travel time.
# - Attach reach order, travel time, and cumulative travel time.

routing_attributes <- network_routing |>
  st_drop_geometry() |>
  select(
    reach_id,
    strahler_order,
    length_m,
    travel_time_hr,
    cumulative_travel_time_hr,
    headwater_reach,
    gage_reach
  ) |>
  tibble::as_tibble()

display_start <- min(
  event_with_effective_precipitation$time,
  na.rm = TRUE
)

display_end <- max(
  event_with_effective_precipitation$time,
  na.rm = TRUE
) +
  hours(
    ceiling(
      max(
        routing_attributes$cumulative_travel_time_hr,
        na.rm = TRUE
      )
    )
  )

display_times <- seq(
  from = display_start,
  to = display_end,
  by = "1 hour"
)

pulse_table <- expand.grid(
  time = display_times,
  reach_id = routing_attributes$reach_id,
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
) |>
  tibble::as_tibble() |>
  left_join(
    routing_attributes,
    by = "reach_id"
  ) |>
  arrange(time, reach_id)


# SECTION A20: PROPAGATE EFFECTIVE PRECIPITATION THROUGH REACHES
# Purpose:
# - Calculate source_time for each reach and display time.
# - Shift the effective-precipitation signal by cumulative travel time.
# - Use linear interpolation for fractional-hour source times.
# - Set times outside the storm signal to zero.

effective_signal <- event_with_effective_precipitation |>
  arrange(time) |>
  select(
    time,
    effective_precipitation_mm
  )

pulse_table <- pulse_table |>
  mutate(
    source_time =
      time -
      dhours(cumulative_travel_time_hr)
  )

pulse_table$pulse_value_mm <-
  approx(
    x = as.numeric(effective_signal$time),
    y = effective_signal$effective_precipitation_mm,
    xout = as.numeric(pulse_table$source_time),
    rule = 1,
    ties = "ordered"
  )$y

pulse_table <- pulse_table |>
  mutate(
    pulse_value_mm =
      if_else(
        is.na(pulse_value_mm),
        0,
        pulse_value_mm
      ),
    pulse_state =
      if_else(
        pulse_value_mm > 0,
        "active",
        "muted"
      )
  )

print(
  pulse_table |>
    summarise(
      number_of_rows = n(),
      number_of_reaches =
        n_distinct(reach_id),
      number_of_display_times =
        n_distinct(time),
      minimum_pulse_value_mm =
        min(pulse_value_mm),
      maximum_pulse_value_mm =
        max(pulse_value_mm),
      active_rows =
        sum(pulse_state == "active")
    ),
  width = 100
)



# SECTION A21: SAVE THE REACH PULSE TABLE
# Purpose:
# - Save the validated reach-level pulse table.

write_csv(
  pulse_table,
  "outputs/reach_pulse_table.csv"
)

file.exists(
  "outputs/reach_pulse_table.csv"
)




# SECTION A22: CREATE A STATIC PULSE TEST MAP
# Purpose:
# - Display the network at the observed discharge-peak time.
# - Show Strahler order using line width.
# - Highlight active and muted pulse states.
# - Highlight the gage-directed reach.

pulse_test_time <-
  as.POSIXct(
    "1989-01-04 17:00:00",
    tz = "UTC"
  )

pulse_frame <- pulse_table |>
  filter(time == pulse_test_time) |>
  select(
    reach_id,
    pulse_value_mm,
    pulse_state
  )

network_pulse_frame <- network_routing |>
  left_join(
    pulse_frame,
    by = "reach_id"
  ) |>
  mutate(
    pulse_state =
      if_else(
        is.na(pulse_state),
        "muted",
        pulse_state
      )
  )

gage_reach_frame <- network_pulse_frame |>
  filter(gage_reach)

pulse_test_map <- ggplot() +
  geom_sf(
    data = network_pulse_frame,
    aes(
      color = pulse_state,
      linewidth = strahler_order
    )
  ) +
  geom_sf(
    data = gage_reach_frame,
    color = "black",
    linewidth = 3
  ) +
  scale_color_manual(
    values = c(
      muted = "grey75",
      active = "red"
    )
  ) +
  scale_linewidth_continuous(
    range = c(0.15, 1.4)
  ) +
  labs(
    title = "Synthetic Network Pulse Test",
    subtitle = paste(
      "Display time:",
      format(
        pulse_test_time,
        "%Y-%m-%d %H:%M UTC"
      )
    ),
    color = "Pulse state",
    linewidth = "Strahler order"
  ) +
  theme_minimal()

print(pulse_test_map)

ggsave(
  "figures/pulse_test_1989-01-04_17-00.png",
  pulse_test_map,
  width = 10,
  height = 8,
  dpi = 300
)




# SECTION A22B: VERIFY THE GAGE-REACH FLAG
# Purpose:
# - Confirm that reach 39784 exists in the routing object.
# - Confirm that exactly one reach is flagged as the gage reach.

print(
  network_routing |>
    st_drop_geometry() |>
    filter(reach_id == gage_reach_id) |>
    select(
      reach_id,
      from_node,
      to_node,
      gage_reach
    ) |>
    tibble::as_tibble(),
  width = 100
)

print(
  network_routing |>
    st_drop_geometry() |>
    summarise(
      gage_reach_count =
        sum(gage_reach, na.rm = TRUE)
    )
)




# SECTION A23: CREATE A THREE-PANEL TEST FRAME
# Purpose:
# - Combine the network, hydrograph, and precipitation panels.
# - Use one synchronized display time.
# - Verify the layout before generating animation frames.

frame_time <- as.POSIXct(
  "1989-01-04 17:00:00",
  tz = "UTC"
)

pulse_frame <- pulse_table |>
  filter(time == frame_time) |>
  select(
    reach_id,
    pulse_value_mm,
    pulse_state
  )

network_frame <- network_routing |>
  left_join(
    pulse_frame,
    by = "reach_id"
  ) |>
  mutate(
    pulse_state =
      if_else(
        is.na(pulse_state),
        "muted",
        pulse_state
      )
  )

gage_frame <- network_frame |>
  filter(gage_reach)

peak_time <- as.POSIXct(
  selected_event_summary_final$peak_discharge_time[[1]],
  tz = "UTC"
)

peak_discharge_m3s <-
  selected_event_summary_final$peak_discharge_ft3s[[1]] *
  0.0283168466

peak_point <- tibble(
  time = peak_time,
  discharge_m3s = peak_discharge_m3s
)

network_panel <- ggplot() +
  geom_sf(
    data = network_frame,
    aes(
      color = pulse_state,
      linewidth = strahler_order
    )
  ) +
  geom_sf(
    data = gage_frame,
    color = "black",
    linewidth = 3,
    inherit.aes = FALSE
  ) +
  scale_color_manual(
    values = c(
      muted = "grey75",
      active = "red"
    )
  ) +
  scale_linewidth_continuous(
    breaks = 1:8,
    labels = as.character(1:8),
    limits = c(1, 8),
    range = c(0.15, 1.4)
  ) +
  labs(
    title = "Synthetic Network Pulse",
    color = "Pulse state",
    linewidth = "Strahler order"
  ) +
  theme_void()

hydrograph_panel <- ggplot(
  event_context,
  aes(x = time, y = discharge_m3s)
) +
  geom_line(color = "black") +
  geom_hline(
    yintercept =
      selected_event_summary_final$baseline_flow_ft3s[[1]] *
      0.0283168466,
    linetype = "dashed",
    color = "orange"
  ) +
  geom_vline(
    xintercept = frame_time,
    linetype = "dotted",
    color = "red"
  ) +
  geom_point(
    data = peak_point,
    color = "red",
    size = 3
  ) +
  scale_x_datetime(
    date_labels = "%b %d\n%H:%M",
    timezone = "UTC"
  ) +
  labs(
    title = "Observed Discharge",
    x = "Time (UTC)",
    y = "Discharge (m³/s)"
  ) +
  theme_minimal()

precipitation_panel <- ggplot(
  event_context,
  aes(x = time, y = precip_mm)
) +
  geom_col(fill = "steelblue") +
  geom_vline(
    xintercept = frame_time,
    linetype = "dotted",
    color = "red"
  ) +
  scale_x_datetime(
    date_labels = "%b %d\n%H:%M",
    timezone = "UTC"
  ) +
  labs(
    title = "Hourly Precipitation",
    x = "Time (UTC)",
    y = "Precipitation (mm/hour)"
  ) +
  theme_minimal()

composite_test_frame <-
  network_panel |
  (hydrograph_panel / precipitation_panel) +
  plot_annotation(
    title = paste(
      "Storm Pulse Through a Synthetic Watershed —",
      format(frame_time, "%Y-%m-%d %H:%M UTC")
    )
  )

print(composite_test_frame)

ggsave(
  "figures/composite_test_frame.png",
  composite_test_frame,
  width = 14,
  height = 8,
  dpi = 300
)




# SECTION A24: GENERATE SYNCHRONIZED ANIMATION FRAMES
# Purpose:
# - Create one composite PNG per hourly display time.
# - Keep all panel scales fixed across frames.
# - Synchronize the network, hydrograph, and precipitation panels.

frame_directory <- "figures/animation_frames"

dir.create(
  frame_directory,
  showWarnings = FALSE,
  recursive = TRUE
)

animation_times <- sort(
  unique(pulse_table$time)
)

fixed_discharge_max <- max(
  event_context$discharge_m3s,
  na.rm = TRUE
) * 1.05

fixed_precipitation_max <- max(
  event_context$precip_mm,
  na.rm = TRUE
) * 1.10

peak_time <- as.POSIXct(
  selected_event_summary_final$peak_discharge_time[[1]],
  tz = "UTC"
)

peak_discharge_m3s <-
  selected_event_summary_final$peak_discharge_ft3s[[1]] *
  0.0283168466

peak_point <- tibble(
  time = peak_time,
  discharge_m3s = peak_discharge_m3s
)

for (frame_index in seq_along(animation_times)) {
  
  frame_time <- animation_times[frame_index]
  
  pulse_frame <- pulse_table |>
    filter(time == frame_time) |>
    select(
      reach_id,
      pulse_value_mm,
      pulse_state
    )
  
  network_frame <- network_routing |>
    left_join(
      pulse_frame,
      by = "reach_id"
    ) |>
    mutate(
      pulse_state =
        if_else(
          is.na(pulse_state),
          "muted",
          pulse_state
        )
    )
  
  gage_frame <- network_frame |>
    filter(gage_reach)
  
  network_panel <- ggplot() +
    geom_sf(
      data = network_frame,
      aes(
        color = pulse_state,
        linewidth = strahler_order
      )
    ) +
    geom_sf(
      data = gage_frame,
      color = "black",
      linewidth = 3,
      inherit.aes = FALSE
    ) +
    scale_color_manual(
      values = c(
        muted = "grey75",
        active = "#3636bf"
      )
    ) +
    scale_linewidth_continuous(
      breaks = 1:8,
      labels = as.character(1:8),
      limits = c(1, 8),
      range = c(0.15, 1.4)
    ) +
    labs(
      title = "Synthetic Network Pulse",
      color = "Pulse state",
      linewidth = "Strahler order"
    ) +
    theme_void()
  
  hydrograph_panel <- ggplot(
    event_context,
    aes(x = time, y = discharge_m3s)
  ) +
    geom_line(color = "black") +
    geom_hline(
      yintercept =
        selected_event_summary_final$
        baseline_flow_ft3s[[1]] *
        0.0283168466,
      linetype = "dashed",
      color = "orange"
    ) +
    geom_vline(
      xintercept = frame_time,
      linetype = "dotted",
      color = "red"
    ) +
    geom_point(
      data = peak_point,
      color = "red",
      size = 3
    ) +
    scale_x_datetime(
      date_labels = "%b %d\n%H:%M",
      timezone = "UTC"
    ) +
    scale_y_continuous(
      limits = c(0, fixed_discharge_max)
    ) +
    labs(
      title = "Observed Discharge",
      x = "Time (UTC)",
      y = "Discharge (m³/s)"
    ) +
    theme_minimal()
  
  precipitation_panel <- ggplot(
    event_context,
    aes(x = time, y = precip_mm)
  ) +
    geom_col(fill = "steelblue") +
    geom_vline(
      xintercept = frame_time,
      linetype = "dotted",
      color = "red"
    ) +
    scale_x_datetime(
      date_labels = "%b %d\n%H:%M",
      timezone = "UTC"
    ) +
    scale_y_continuous(
      limits = c(0, fixed_precipitation_max)
    ) +
    labs(
      title = "Hourly Precipitation",
      x = "Time (UTC)",
      y = "Precipitation (mm/hour)"
    ) +
    theme_minimal()
  
  composite_frame <-
    network_panel |
    (hydrograph_panel / precipitation_panel) +
    plot_annotation(
      title = paste(
        "Storm Pulse Through a Synthetic Watershed —",
        format(frame_time, "%Y-%m-%d %H:%M UTC")
      )
    )
  
  frame_path <- file.path(
    frame_directory,
    sprintf(
      "frame_%03d.png",
      frame_index
    )
  )
  
  ggsave(
    filename = frame_path,
    plot = composite_frame,
    width = 14,
    height = 8,
    dpi = 200
  )
  
  message(
    "Saved frame ",
    frame_index,
    " of ",
    length(animation_times)
  )
}







# SECTION A25: VERIFY ANIMATION FRAMES
# Purpose:
# - Confirm that all expected composite frames were created.

frame_files <- list.files(
  frame_directory,
  pattern = "^frame_[0-9]{3}\\.png$",
  full.names = TRUE
)

frame_check <- tibble(
  expected_frames = length(animation_times),
  created_frames = length(frame_files),
  first_frame = min(frame_files),
  last_frame = max(frame_files)
)

print(frame_check, width = 100)







# SECTION A26: ASSEMBLE THE STORM PULSE GIF
# Purpose:
# - Convert verified PNG frames into a looping GIF.
# - Preserve chronological frame order.
# - Resize the GIF to a manageable web-display size.

library(gifski)

frame_files <- sort(
  list.files(
    "figures/animation_frames",
    pattern = "^frame_[0-9]{3}\\.png$",
    full.names = TRUE
  )
)

animation_path <- "outputs/storm_animation.gif"

gifski::gifski(
  png_files = frame_files,
  gif_file = animation_path,
  width = 1400,
  height = 800,
  delay = 0.75,
  loop = TRUE,
  progress = TRUE
)

animation_check <- file.info(
  animation_path
)

print(animation_check)
file.exists(animation_path)


# SECTION Q1: INSPECT THE EXISTING QUARTO REPORT
# Purpose:
# - Check whether index.qmd already contains content.
# - Display the current YAML and headings.
# - Avoid changing the existing report.

qmd_lines <- readLines(
  "index.qmd",
  warn = FALSE
)

cat(
  paste(
    seq_len(min(length(qmd_lines), 40)),
    qmd_lines[seq_len(min(length(qmd_lines), 40))],
    sep = ": "
  ),
  sep = "\n"
)

cat("\nCurrent headings:\n")

grep(
  "^#{1,6} ",
  qmd_lines,
  value = TRUE
)


# SECTION Q8: IDENTIFY THE RENDERED HTML FILE

list.files(
  pattern = "\\.html$",
  full.names = TRUE
)
# SECTION Q9: CREATE THE FINAL GITHUB PAGES HTML FILE

file.copy(
  from = "./index_repaired_fixed (1).html",
  to = "./index.html",
  overwrite = TRUE
)

file.exists("./index.html")
