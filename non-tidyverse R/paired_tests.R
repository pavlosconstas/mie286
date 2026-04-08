source(file.path(tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) "."), "load_data.R"))

# Summary table: mean, median, sd of mean_abs_async and iti_sd by condition
conditions <- unique(summaries$condition)
result <- do.call(rbind, lapply(conditions, function(cond) {
  sub <- summaries[summaries$condition == cond, ]
  data.frame(
    condition               = cond,
    mean_abs_async_mean     = mean(sub$mean_abs_async),
    mean_abs_async_median   = median(sub$mean_abs_async),
    mean_abs_async_sd       = sd(sub$mean_abs_async),
    iti_sd_mean             = mean(sub$iti_sd),
    iti_sd_median           = median(sub$iti_sd),
    iti_sd_sd               = sd(sub$iti_sd),
    stringsAsFactors        = FALSE
  )
}))
print(result)

cat("\n=== Paired t-test: Mean Absolute Asynchrony ===\n")
t_async <- t.test(wide$mean_abs_async_auditory, wide$mean_abs_async_visual, paired = TRUE)
print(t_async)

cat("\n=== Paired t-test: ITI Standard Deviation ===\n")
t_iti <- t.test(wide$iti_sd_auditory, wide$iti_sd_visual, paired = TRUE)
print(t_iti)
