parse_array <- function(s) as.numeric(strsplit(gsub("\\[|\\]", "", s), ",")[[1]])

BPM <- 80
PERIOD <- 60 / BPM * 1000

trials_raw <- read.csv("trials_rows.csv", stringsAsFactors = FALSE)
trials_raw <- trials_raw[trials_raw$is_practice == FALSE, ]

# Expand each trial row into one row per tap
taps_list <- lapply(seq_len(nrow(trials_raw)), function(i) {
  row <- trials_raw[i, ]
  tap_vals <- parse_array(row$tap_timestamps)
  data.frame(
    participant_id = row$participant_id,
    condition      = row$condition,
    taps           = tap_vals,
    stringsAsFactors = FALSE
  )
})
taps <- do.call(rbind, taps_list)
rownames(taps) <- NULL

# Compute async and iti per participant/condition group
taps <- do.call(rbind, lapply(
  split(taps, list(taps$participant_id, taps$condition)),
  function(grp) {
    grp <- grp[order(grp$taps), ]
    grp$async_signed <- ((grp$taps + PERIOD / 2) %% PERIOD) - PERIOD / 2
    grp$async_abs    <- abs(grp$async_signed)
    grp$iti          <- c(NA, diff(grp$taps))
    grp$tap_num      <- seq_len(nrow(grp))
    grp
  }
))
rownames(taps) <- NULL

# Per-participant, per-condition summaries
summaries <- do.call(rbind, lapply(
  split(taps, list(taps$participant_id, taps$condition)),
  function(grp) {
    data.frame(
      participant_id    = grp$participant_id[1],
      condition         = grp$condition[1],
      mean_abs_async    = mean(grp$async_abs),
      mean_signed_async = mean(grp$async_signed),
      iti_sd            = sd(grp$iti, na.rm = TRUE),
      n_taps            = nrow(grp),
      stringsAsFactors  = FALSE
    )
  }
))
rownames(summaries) <- NULL

# Wide format: one row per participant, columns for each condition x variable
conditions <- unique(summaries$condition)
wide <- summaries[summaries$condition == conditions[1],
                  c("participant_id", "mean_abs_async", "mean_signed_async", "iti_sd")]
for (var in c("mean_abs_async", "mean_signed_async", "iti_sd")) {
  names(wide)[names(wide) == var] <- paste0(var, "_", conditions[1])
}
for (cond in conditions[-1]) {
  sub <- summaries[summaries$condition == cond,
                   c("participant_id", "mean_abs_async", "mean_signed_async", "iti_sd")]
  for (var in c("mean_abs_async", "mean_signed_async", "iti_sd")) {
    names(sub)[names(sub) == var] <- paste0(var, "_", cond)
  }
  wide <- merge(wide, sub, by = "participant_id")
}
rownames(wide) <- NULL
