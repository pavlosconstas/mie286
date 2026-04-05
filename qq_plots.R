source("load_data.R")

diffs <- wide %>%
  transmute(
    participant_id,
    async_diff = mean_abs_async_auditory - mean_abs_async_visual,
    iti_diff   = iti_sd_auditory - iti_sd_visual
  ) %>%
  pivot_longer(-participant_id, names_to = "variable", values_to = "diff") %>%
  mutate(variable = recode(variable,
                           async_diff = "Mean Absolute Asynchrony",
                           iti_diff   = "ITI Standard Deviation"
  ))

p_qq <- diffs %>%
  ggplot(aes(sample = diff)) +
  stat_qq() +
  stat_qq_line(color = "red") +
  facet_wrap(~variable, scales = "free") +
  labs(x = "Theoretical quantiles", y = "Sample quantiles (ms)",
       title = "Q-Q plots of paired differences (auditory - visual)") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

ggsave("figures/qq_plots.pdf", p_qq, width = 8, height = 4, dpi = 300)
print(p_qq)
