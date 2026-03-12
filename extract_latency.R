library(tidyverse)
library(ggthemes)

condition <- "auditory"
participant_id <- "02bfd013-472b-4367-875c-dafe383ccb19"
freq <- 80  # BPM
ts_millis <- 60/freq * 1000

trials <- read_csv("trials_rows.csv") %>%
  filter(
    condition == !!condition,
    is_practice == FALSE,
    participant_id == !!participant_id
  )

all_times_concat <- trials %>%
  pull(tap_timestamps) %>%
  map(~ as.numeric(strsplit(gsub("\\[|\\]", "", .), ",")[[1]])) %>% # parse the tap because of how it is saved
  unlist()

wrapped <- ((all_times_concat + ts_millis/2) %% ts_millis) - ts_millis/2

mean(wrapped)
sd(wrapped)

plot_data <- tibble(
  time = all_times_concat,
  wrapped = wrapped
)

plot <- plot_data %>%
  ggplot(aes(x = time, y = wrapped)) +
  geom_point(color = "#ff33c9", size = 2.5, alpha = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50", alpha = 0.5) +
  ylim(-375, 375) +
  labs(
    title = sprintf("%s trial phases", condition),
    x = "time (ms)",
    y = "time mod 750 (ms)"
  ) +
  theme_bw() + 
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

print(plot)
ggsave("figures/test.pdf", plot, width = 9, height = 6, dpi = 300)
