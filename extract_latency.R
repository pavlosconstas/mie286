trials <- read.csv("trials_rows.csv")

freq <- 80 # BPM
ts_millis <- 60/80 * 1000

condition <- "visual"

condition_trials <- trials[trials$condition == condition & trials$is_practice == "false" & 
  trials$participant_id == "192553fd-7280-42f3-a333-04c5800fa85f", ] # remove the and for all

all_times <- lapply(condition_trials$tap_timestamps, function(x) {
  as.numeric(strsplit(gsub("\\[|\\]", "", x), ",")[[1]]) # deal with parsing of the data. YYZ this is ur fault.
})

all_times_concat <- unlist(all_times)

wrapped <- ((all_times_concat + ts_millis/2) %% ts_millis) - ts_millis/2

mean(wrapped)
sd(wrapped)

pdf("figures/test.pdf")
plot(all_times_concat, wrapped,
     main = sprintf("% s trial phases", condition),
     xlab = "time (ms)",
     ylab = "ts mod 750 (ms)",
     ylim = c(-375, 375),
     pch = 16)
dev.off()


