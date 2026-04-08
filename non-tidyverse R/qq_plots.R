source(file.path(tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) "."), "load_data.R"))

# Compute paired differences
async_diff <- wide$mean_abs_async_auditory - wide$mean_abs_async_visual
iti_diff   <- wide$iti_sd_auditory - wide$iti_sd_visual

var_labels <- c("Mean Absolute Asynchrony", "ITI Standard Deviation")
diff_list  <- list(async_diff, iti_diff)

pdf("figures/qq_plots.pdf", width = 8, height = 4)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
for (i in seq_along(diff_list)) {
  qqnorm(diff_list[[i]],
         main = var_labels[i],
         xlab = "Theoretical quantiles",
         ylab = "Sample quantiles (ms)")
  qqline(diff_list[[i]], col = "red")
}
mtext("Q-Q plots of paired differences (auditory - visual)",
      side = 3, line = -1.5, outer = TRUE, font = 2)
dev.off()

# Also display interactively
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
for (i in seq_along(diff_list)) {
  qqnorm(diff_list[[i]],
         main = var_labels[i],
         xlab = "Theoretical quantiles",
         ylab = "Sample quantiles (ms)")
  qqline(diff_list[[i]], col = "red")
}
mtext("Q-Q plots of paired differences (auditory - visual)",
      side = 3, line = -1.5, outer = TRUE, font = 2)
