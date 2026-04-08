source(file.path(tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) "."), "load_data.R"))

# Fit slope of ITI vs tap number per participant per condition
drift <- do.call(rbind, lapply(
  split(taps, list(taps$participant_id, taps$condition)),
  function(grp) {
    fit <- lm(iti ~ tap_num, data = grp)
    data.frame(
      participant_id = grp$participant_id[1],
      condition      = grp$condition[1],
      slope          = coef(fit)[["tap_num"]],
      stringsAsFactors = FALSE
    )
  }
))
rownames(drift) <- NULL

# Descriptive stats
conditions <- unique(drift$condition)
desc <- do.call(rbind, lapply(conditions, function(cond) {
  sub <- drift[drift$condition == cond, ]
  data.frame(condition = cond, mean_slope = mean(sub$slope), sd_slope = sd(sub$slope))
}))
print(desc)

# One-sample t-test: is mean slope != 0 within each condition?
cat("\n=== Drift from zero: auditory ===\n")
print(t.test(drift$slope[drift$condition == "auditory"]))

cat("\n=== Drift from zero: visual ===\n")
print(t.test(drift$slope[drift$condition == "visual"]))

# Paired t-test: does drift differ between conditions?
aud <- drift[drift$condition == "auditory", c("participant_id", "slope")]
vis <- drift[drift$condition == "visual",   c("participant_id", "slope")]
drift_wide <- merge(aud, vis, by = "participant_id", suffixes = c("_auditory", "_visual"))

cat("\n=== Paired t-test: drift slope auditory vs visual ===\n")
print(t.test(drift_wide$slope_auditory, drift_wide$slope_visual, paired = TRUE))
