library(tidyverse)

parse_array <- function(s) as.numeric(strsplit(gsub("\\[|\\]", "", s), ",")[[1]])

BPM <- 80
PERIOD <- 60 / BPM * 1000

trials_raw <- read_csv("trials_rows.csv", show_col_types = FALSE) %>%
  filter(is_practice == FALSE)

taps <- trials_raw %>%
  mutate(
    beats = map(beat_timestamps, parse_array),
    taps = map(tap_timestamps, parse_array)
  ) %>%
  select(participant_id, condition, beats, taps) %>%
  unnest(taps) %>%
  group_by(participant_id, condition) %>%
  mutate(
    async_signed = ((taps + PERIOD / 2) %% PERIOD) - PERIOD / 2,
    async_abs = abs(async_signed),
    iti = taps - lag(taps),
    tap_num = row_number()
  ) %>%
  ungroup()

# Per-participant, per-condition summaries
summaries <- taps %>%
  group_by(participant_id, condition) %>%
  summarise(
    mean_abs_async = mean(async_abs),
    mean_signed_async = mean(async_signed),
    iti_sd = sd(iti, na.rm = TRUE),
    n_taps = n(),
    .groups = "drop"
  )

wide <- summaries %>%
  pivot_wider(
    id_cols = participant_id,
    names_from = condition,
    values_from = c(mean_abs_async, mean_signed_async, iti_sd)
  )
