source(file.path(tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) "."), "load_data.R"))

conditions <- unique(taps$condition)

pdf("figures/async_histograms.pdf", width = 8, height = 6)
op <- par(mfrow = c(length(conditions), 1), mar = c(4, 4, 3, 1))

for (cond in conditions) {
  sub <- taps[taps$condition == cond, ]
  hist(sub$async_signed,
       breaks = seq(floor(min(taps$async_signed) / 20) * 20,
                    ceiling(max(taps$async_signed) / 20) * 20,
                    by = 20),
       col    = rgb(0.2, 0.4, 0.8, 0.6),
       border = "white",
       xlab   = "Signed asynchrony (ms)",
       ylab   = "Count",
       main   = tools::toTitleCase(cond))
  abline(v = 0, lty = 2, col = "gray40")
}

mtext("Tap asynchrony distributions by condition",
      side = 3, line = -1.5, outer = TRUE, font = 2)
par(op)
dev.off()

# Also display interactively
op <- par(mfrow = c(length(conditions), 1), mar = c(4, 4, 3, 1))
for (cond in conditions) {
  sub <- taps[taps$condition == cond, ]
  hist(sub$async_signed,
       breaks = seq(floor(min(taps$async_signed) / 20) * 20,
                    ceiling(max(taps$async_signed) / 20) * 20,
                    by = 20),
       col    = rgb(0.2, 0.4, 0.8, 0.6),
       border = "white",
       xlab   = "Signed asynchrony (ms)",
       ylab   = "Count",
       main   = tools::toTitleCase(cond))
  abline(v = 0, lty = 2, col = "gray40")
}
mtext("Tap asynchrony distributions by condition",
      side = 3, line = -1.5, outer = TRUE, font = 2)
par(op)
