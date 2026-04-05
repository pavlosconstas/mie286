source("load_data.R")
library(knitr)
library(kableExtra)

desc <- summaries %>%
  group_by(condition) %>%
  summarise(
    async_mean   = sprintf("%.1f", mean(mean_abs_async)),
    async_median = sprintf("%.1f", median(mean_abs_async)),
    async_sd     = sprintf("%.1f", sd(mean_abs_async)),
    iti_mean     = sprintf("%.1f", mean(iti_sd)),
    iti_median   = sprintf("%.1f", median(iti_sd)),
    iti_sd       = sprintf("%.1f", sd(iti_sd)),
    .groups = "drop"
  ) %>%
  mutate(condition = str_to_title(condition))

colnames(desc) <- c("Condition",
                    "Mean", "Median", "SD",
                    "Mean", "Median", "SD")

latex_out <- kable(desc, format = "latex", booktabs = TRUE, align = "lcccccc",
                   caption = "Descriptive statistics by condition (all values in ms).",
                   label = "descriptives") %>%
  add_header_above(c(" " = 1,
                     "Mean Absolute Asynchrony" = 3,
                     "ITI Standard Deviation" = 3))

cat(latex_out, file = "tables/descriptives.tex")
cat(latex_out)
