source(file.path(tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) "."), "load_data.R"))
library(knitr)
library(kableExtra)

conditions <- unique(summaries$condition)
desc <- do.call(rbind, lapply(conditions, function(cond) {
  sub <- summaries[summaries$condition == cond, ]
  data.frame(
    Condition    = tools::toTitleCase(cond),
    async_mean   = sprintf("%.1f", mean(sub$mean_abs_async)),
    async_median = sprintf("%.1f", median(sub$mean_abs_async)),
    async_sd     = sprintf("%.1f", sd(sub$mean_abs_async)),
    iti_mean     = sprintf("%.1f", mean(sub$iti_sd)),
    iti_median   = sprintf("%.1f", median(sub$iti_sd)),
    iti_sd       = sprintf("%.1f", sd(sub$iti_sd)),
    stringsAsFactors = FALSE
  )
}))

colnames(desc) <- c("Condition",
                    "Mean", "Median", "SD",
                    "Mean", "Median", "SD")

latex_out <- kable(desc, format = "latex", booktabs = TRUE, align = "lcccccc",
                   caption = "Descriptive statistics by condition (all values in ms).",
                   label = "descriptives") |>
  add_header_above(c(" " = 1,
                     "Mean Absolute Asynchrony" = 3,
                     "ITI Standard Deviation" = 3))

cat(latex_out, file = "tables/descriptives.tex")
cat(latex_out)
