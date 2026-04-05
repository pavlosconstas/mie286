source("load_data.R")

summaries %>%
  group_by(condition) %>%
  summarise(
    across(c(mean_abs_async, iti_sd),
           list(mean = mean, median = median, sd = sd),
           .names = "{.col}_{.fn}")
  ) %>%
  print()

cat("\n=== Paired t-test: Mean Absolute Asynchrony ===\n")
t_async <- t.test(wide$mean_abs_async_auditory, wide$mean_abs_async_visual, paired = TRUE)
print(t_async)

cat("\n=== Paired t-test: ITI Standard Deviation ===\n")
t_iti <- t.test(wide$iti_sd_auditory, wide$iti_sd_visual, paired = TRUE)
print(t_iti)
