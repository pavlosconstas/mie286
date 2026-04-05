source("load_data.R")

# Fit slope of ITI vs tap number per participant per condition
drift <- taps %>%
  group_by(participant_id, condition) %>%
  summarise(
    slope = coef(lm(iti ~ tap_num))[2],
    .groups = "drop"
  )

# Descriptive stats
drift %>%
  group_by(condition) %>%
  summarise(mean_slope = mean(slope), sd_slope = sd(slope)) %>%
  print()

# One-sample t-test: is mean slope != 0 within each condition?
cat("\n=== Drift from zero: auditory ===\n")
t.test(drift %>% filter(condition == "auditory") %>% pull(slope)) %>% print()

cat("\n=== Drift from zero: visual ===\n")
t.test(drift %>% filter(condition == "visual") %>% pull(slope)) %>% print()

# Paired t-test: does drift differ between conditions?
drift_wide <- drift %>%
  pivot_wider(id_cols = participant_id, names_from = condition, values_from = slope)

cat("\n=== Paired t-test: drift slope auditory vs visual ===\n")
t.test(drift_wide$auditory, drift_wide$visual, paired = TRUE) %>% print()
