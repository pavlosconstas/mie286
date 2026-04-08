condition_val   <- "auditory"
participant_val <- "3"
freq            <- 80  # BPM
ts_millis       <- 60 / freq * 1000

trials <- read.csv("trials_rows.csv", stringsAsFactors = FALSE)
trials <- trials[trials$condition == condition_val &
                 trials$is_practice == FALSE &
                 trials$participant_id == participant_val, ]

parse_array <- function(s) as.numeric(strsplit(gsub("\\[|\\]", "", s), ",")[[1]])

all_times_concat <- unlist(lapply(trials$tap_timestamps, parse_array))

wrapped <- ((all_times_concat + ts_millis / 2) %% ts_millis) - ts_millis / 2

cat("Mean:", mean(wrapped), "\n")
cat("SD:  ", sd(wrapped),   "\n")

pdf("figures/test.pdf", width = 9, height = 6)
plot(all_times_concat, wrapped,
     col  = "#ff33c9",
     pch  = 16,
     cex  = 1.2,
     ylim = c(-375, 375),
     xlab = "time (ms)",
     ylab = "time mod 750 (ms)",
     main = sprintf("%s trial phases", condition_val))
abline(h = 0, lty = 2, col = "gray50")
dev.off()

# Also display interactively
plot(all_times_concat, wrapped,
     col  = "#ff33c9",
     pch  = 16,
     cex  = 1.2,
     ylim = c(-375, 375),
     xlab = "time (ms)",
     ylab = "time mod 750 (ms)",
     main = sprintf("%s trial phases", condition_val))
abline(h = 0, lty = 2, col = "gray50")
