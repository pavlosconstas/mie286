source("load_data.R")

p_hist <- taps %>%
  ggplot(aes(x = async_signed, fill = condition)) +
  geom_histogram(binwidth = 20, alpha = 0.6, position = "identity") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray40") +
  facet_wrap(~condition, ncol = 1) +
  labs(x = "Signed asynchrony (ms)", y = "Count",
       title = "Tap asynchrony distributions by condition") +
  theme_bw() +
  theme(legend.position = "none",
        plot.title = element_text(hjust = 0.5, face = "bold"))

ggsave("figures/async_histograms.pdf", p_hist, width = 8, height = 6, dpi = 300)
print(p_hist)

