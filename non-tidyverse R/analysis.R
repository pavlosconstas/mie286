# ── Helpers ───────────────────────────────────────────────────────────────────

# Parse a Python-style list string "[1,2,3]" into a numeric vector
parse_array <- function(s) {
  s <- gsub("\\[|\\]", "", s)
  as.numeric(strsplit(s, ",")[[1]])
}

# Capitalise the first letter of each word
title_case <- function(s) {
  words <- strsplit(s, " ")[[1]]
  paste(paste0(toupper(substring(words, 1, 1)), substring(words, 2)), collapse = " ")
}

# ── Constants ─────────────────────────────────────────────────────────────────

BPM    <- 80
PERIOD <- 60 / BPM * 1000   # ms per beat (750 ms)

# ── Load & filter data ────────────────────────────────────────────────────────

trials_raw <- read.csv("trials_rows.csv", stringsAsFactors = FALSE)
trials_raw <- trials_raw[trials_raw$is_practice == FALSE, ]

# ── Build taps table (one row per tap) ───────────────────────────────────────

taps <- data.frame()
for (i in seq_len(nrow(trials_raw))) {
  tap_vals <- parse_array(trials_raw$tap_timestamps[i])
  chunk <- data.frame(
    participant_id = trials_raw$participant_id[i],
    condition      = trials_raw$condition[i],
    taps           = tap_vals,
    stringsAsFactors = FALSE
  )
  taps <- rbind(taps, chunk)
}

# Sort so taps are in time order within each participant/condition
taps <- taps[order(taps$participant_id, taps$condition, taps$taps), ]
rownames(taps) <- NULL

# Asynchrony: how far each tap is from the nearest beat (signed and absolute)
taps$async_signed <- ((taps$taps + PERIOD / 2) %% PERIOD) - PERIOD / 2
taps$async_abs    <- abs(taps$async_signed)

# ITI (inter-tap interval) and tap number, computed within each participant/condition
taps$iti     <- NA
taps$tap_num <- NA

groups <- unique(taps[, c("participant_id", "condition")])
for (i in seq_len(nrow(groups))) {
  pid  <- groups$participant_id[i]
  cond <- groups$condition[i]
  idx  <- which(taps$participant_id == pid & taps$condition == cond)
  taps$iti[idx]     <- c(NA, diff(taps$taps[idx]))
  taps$tap_num[idx] <- seq_along(idx)
}

# ── Per-participant summaries ─────────────────────────────────────────────────

sum_abs    <- aggregate(async_abs   ~ participant_id + condition, data = taps, FUN = mean)
sum_signed <- aggregate(async_signed ~ participant_id + condition, data = taps, FUN = mean)
sum_iti    <- aggregate(iti ~ participant_id + condition, data = taps,
                        FUN = function(x) sd(x, na.rm = TRUE))
sum_n      <- aggregate(taps ~ participant_id + condition, data = taps, FUN = length)

summaries <- merge(sum_abs,    sum_signed, by = c("participant_id", "condition"))
summaries <- merge(summaries,  sum_iti,    by = c("participant_id", "condition"))
summaries <- merge(summaries,  sum_n,      by = c("participant_id", "condition"))
names(summaries)[3:6] <- c("mean_abs_async", "mean_signed_async", "iti_sd", "n_taps")

# ── Wide format (one row per participant) ─────────────────────────────────────

aud  <- summaries[summaries$condition == "auditory", ]
vis  <- summaries[summaries$condition == "visual",   ]
wide <- merge(aud, vis, by = "participant_id", suffixes = c("_auditory", "_visual"))

# ── Descriptives table ────────────────────────────────────────────────────────

conditions <- unique(summaries$condition)
desc <- data.frame()
for (cond in conditions) {
  sub <- summaries[summaries$condition == cond, ]
  desc <- rbind(desc, data.frame(
    Condition    = title_case(cond),
    async_mean   = sprintf("%.1f", mean(sub$mean_abs_async)),
    async_median = sprintf("%.1f", median(sub$mean_abs_async)),
    async_sd     = sprintf("%.1f", sd(sub$mean_abs_async)),
    iti_mean     = sprintf("%.1f", mean(sub$iti_sd)),
    iti_median   = sprintf("%.1f", median(sub$iti_sd)),
    iti_sd       = sprintf("%.1f", sd(sub$iti_sd)),
    stringsAsFactors = FALSE
  ))
}

colnames(desc) <- c("Condition", "Mean", "Median", "SD", "Mean", "Median", "SD")

# Build LaTeX table by hand
latex_rows <- ""
for (i in seq_len(nrow(desc))) {
  latex_rows <- paste0(latex_rows, paste(desc[i, ], collapse = " & "), " \\\\\n")
}
latex_out <- paste0(
  "\\begin{table}\n",
  "\\caption{Descriptive statistics by condition (all values in ms).}\n",
  "\\label{tab:descriptives}\n",
  "\\begin{tabular}{lcccccc}\n",
  "\\toprule\n",
  " & \\multicolumn{3}{c}{Mean Absolute Asynchrony} & \\multicolumn{3}{c}{ITI Standard Deviation} \\\\\n",
  "\\cmidrule(lr){2-4} \\cmidrule(lr){5-7}\n",
  "Condition & Mean & Median & SD & Mean & Median & SD \\\\\n",
  "\\midrule\n",
  latex_rows,
  "\\bottomrule\n",
  "\\end{tabular}\n",
  "\\end{table}\n"
)

cat(latex_out, file = "tables/descriptives.tex")
cat(latex_out)

# ── Paired t-tests ────────────────────────────────────────────────────────────

cat("\n=== Summary by condition ===\n")
for (cond in conditions) {
  sub <- summaries[summaries$condition == cond, ]
  cat(sprintf("\n%s: async mean=%.1f, median=%.1f, sd=%.1f | iti_sd mean=%.1f, median=%.1f, sd=%.1f\n",
              title_case(cond),
              mean(sub$mean_abs_async), median(sub$mean_abs_async), sd(sub$mean_abs_async),
              mean(sub$iti_sd),         median(sub$iti_sd),         sd(sub$iti_sd)))
}

cat("\n=== Paired t-test: Mean Absolute Asynchrony ===\n")
print(t.test(wide$mean_abs_async_auditory, wide$mean_abs_async_visual, paired = TRUE))

cat("\n=== Paired t-test: ITI Standard Deviation ===\n")
print(t.test(wide$iti_sd_auditory, wide$iti_sd_visual, paired = TRUE))

# ── Drift analysis ────────────────────────────────────────────────────────────

drift <- data.frame()
for (i in seq_len(nrow(groups))) {
  pid  <- groups$participant_id[i]
  cond <- groups$condition[i]
  sub  <- taps[taps$participant_id == pid & taps$condition == cond, ]
  fit  <- lm(iti ~ tap_num, data = sub)
  drift <- rbind(drift, data.frame(
    participant_id = pid,
    condition      = cond,
    slope          = coef(fit)[["tap_num"]],
    stringsAsFactors = FALSE
  ))
}

cat("\n=== Drift descriptives ===\n")
for (cond in conditions) {
  sub <- drift[drift$condition == cond, ]
  cat(sprintf("%s: mean slope = %.4f, sd = %.4f\n", cond, mean(sub$slope), sd(sub$slope)))
}

cat("\n=== Drift from zero: auditory ===\n")
print(t.test(drift$slope[drift$condition == "auditory"]))

cat("\n=== Drift from zero: visual ===\n")
print(t.test(drift$slope[drift$condition == "visual"]))

drift_aud  <- drift[drift$condition == "auditory", c("participant_id", "slope")]
drift_vis  <- drift[drift$condition == "visual",   c("participant_id", "slope")]
drift_wide <- merge(drift_aud, drift_vis, by = "participant_id", suffixes = c("_auditory", "_visual"))

cat("\n=== Paired t-test: drift slope auditory vs visual ===\n")
print(t.test(drift_wide$slope_auditory, drift_wide$slope_visual, paired = TRUE))

# ── Histograms ────────────────────────────────────────────────────────────────

br <- seq(floor(min(taps$async_signed) / 20) * 20,
          ceiling(max(taps$async_signed) / 20) * 20,
          by = 20)

plot_histograms <- function() {
  par(mfrow = c(length(conditions), 1), mar = c(4, 4, 3, 1))
  for (cond in conditions) {
    sub <- taps[taps$condition == cond, ]
    hist(sub$async_signed, breaks = br,
         col = rgb(0.2, 0.4, 0.8, 0.6), border = "white",
         xlab = "Signed asynchrony (ms)", ylab = "Count",
         main = title_case(cond))
    abline(v = 0, lty = 2, col = "gray40")
  }
  mtext("Tap asynchrony distributions by condition",
        side = 3, line = -1.5, outer = TRUE, font = 2)
}

pdf("figures/async_histograms.pdf", width = 8, height = 6)
plot_histograms()
dev.off()
plot_histograms()

# ── Q-Q plots ─────────────────────────────────────────────────────────────────

async_diff <- wide$mean_abs_async_auditory - wide$mean_abs_async_visual
iti_diff   <- wide$iti_sd_auditory - wide$iti_sd_visual

plot_qq <- function() {
  par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
  qqnorm(async_diff, main = "Mean Absolute Asynchrony",
         xlab = "Theoretical quantiles", ylab = "Sample quantiles (ms)")
  qqline(async_diff, col = "red")
  qqnorm(iti_diff, main = "ITI Standard Deviation",
         xlab = "Theoretical quantiles", ylab = "Sample quantiles (ms)")
  qqline(iti_diff, col = "red")
  mtext("Q-Q plots of paired differences (auditory - visual)",
        side = 3, line = -1.5, outer = TRUE, font = 2)
}

pdf("figures/qq_plots.pdf", width = 8, height = 4)
plot_qq()
dev.off()
plot_qq()

# ── Extract latency plot (single participant) ─────────────────────────────────

condition_val   <- "auditory"
participant_val <- "3"

trials_sub <- trials_raw[trials_raw$condition    == condition_val &
                          trials_raw$participant_id == participant_val, ]

all_taps <- unlist(lapply(trials_sub$tap_timestamps, parse_array))
wrapped  <- ((all_taps + PERIOD / 2) %% PERIOD) - PERIOD / 2

cat(sprintf("\nExtract latency — participant %s (%s):\n", participant_val, condition_val))
cat("Mean:", mean(wrapped), "\n")
cat("SD:  ", sd(wrapped),   "\n")

plot_latency <- function() {
  plot(all_taps, wrapped,
       col = "#ff33c9", pch = 16, cex = 1.2,
       ylim = c(-375, 375),
       xlab = "time (ms)", ylab = "time mod 750 (ms)",
       main = sprintf("%s trial phases", condition_val))
  abline(h = 0, lty = 2, col = "gray50")
}

pdf("figures/test.pdf", width = 9, height = 6)
plot_latency()
dev.off()
plot_latency()
