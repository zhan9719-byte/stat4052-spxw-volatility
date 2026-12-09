# Post hoc check on the original contract-forecast cohort.
# Fit choices and row-level forecasts come from the original pre-test procedure.
pred <- readRDS("build/final_predictions.rds")
weights <- read.csv("results/triplet_weights.csv", stringsAsFactors = FALSE)
methods <- c("Ridge", "GAM", "Random forest")
bands <- c("Narrow", "Middle", "Wide")
dates <- sort(unique(pred$target_date))
forecast_cols <- unlist(lapply(methods, paste, c("Own", "Neighbors"), sep = ":"))
stopifnot(nrow(pred) == 84362L, length(dates) == 42L,
          !anyDuplicated(pred[c("target_date", "contract")]),
          all(forecast_cols %in% names(pred)),
          all(is.finite(as.matrix(pred[c(forecast_cols, "rel_spread", "delta_iv")]))))

# Use the same zero-look-ahead spread thresholds as the fixed-triplet analysis.
cutpoints <- as.numeric(weights$upper_cut_exact[match(bands[1:2], weights$band)])
stopifnot(length(cutpoints) == 2L, all(is.finite(cutpoints)), diff(cutpoints) > 0)
pred$band <- cut(pred$rel_spread, c(-Inf, cutpoints, Inf), labels = bands,
                 include.lowest = TRUE, right = TRUE)
counts <- table(pred$target_date, pred$band)
stopifnot(all(colSums(counts) > 0), sum(counts) == nrow(pred))

# Common consecutive-session draws keep all contracts and model errors from a
# given date together; positive gains mean lower error with neighboring quotes.
set.seed(4052)
ndays <- length(dates)
block_length <- 5L
draws <- replicate(10000L, {
  starts <- sample.int(ndays, ceiling(ndays / block_length), replace = TRUE)
  indices <- as.vector(outer(0:(block_length - 1L), starts - 1L, "+"))
  1L + (indices[seq_len(ndays)] %% ndays)
})
# Reuse paired date indices for a direct wide-minus-narrow gain contrast.
block_ci <- function(differences) {
  resampled <- matrix(differences[draws], nrow = ndays)
  means <- colMeans(resampled, na.rm = TRUE)
  stopifnot(all(is.finite(means)))
  unname(quantile(means, c(.025, .975)))
}
summary_rows <- list()
moderation_rows <- list()
date_rows <- list()
total_losses <- read.csv("results/daily_scores.csv", stringsAsFactors = FALSE)
for (method in methods) {
  err_own <- abs(pred$delta_iv - pred[[paste(method, "Own", sep = ":")]])
  err_neighbors <- abs(pred$delta_iv - pred[[paste(method, "Neighbors", sep = ":")]])
  revision <- abs(pred[[paste(method, "Neighbors", sep = ":")]] -
                  pred[[paste(method, "Own", sep = ":")]])
  day_scores <- aggregate(list(own_mae = err_own, neighbor_mae = err_neighbors,
                               abs_revision = revision),
                          by = list(date = pred$target_date, band = pred$band), FUN = mean)
  day_scores$n <- as.integer(counts[cbind(match(day_scores$date, dates),
                                         match(day_scores$band, bands))])
  day_scores$gain <- day_scores$own_mae - day_scores$neighbor_mae
  day_scores$method <- method
  date_rows[[method]] <- day_scores
  wide <- day_scores[day_scores$band == "Wide", ]
  narrow <- day_scores[day_scores$band == "Narrow", ]
  differential <- wide$gain[match(dates, wide$date)] - narrow$gain[match(dates, narrow$date)]
  ci <- block_ci(differential)
  moderation_rows[[method]] <- data.frame(method = method, dates = sum(is.finite(differential)),
      wide_minus_narrow_gain = mean(differential, na.rm = TRUE), lower_95 = ci[1], upper_95 = ci[2])
  errors <- list(Own = err_own, Neighbors = err_neighbors)
  for (features in names(errors)) {
    published <- total_losses[total_losses$method == method &
                              total_losses$features == features, ]
    daily_all <- tapply(errors[[features]], pred$target_date, mean)
    stopifnot(max(abs(unname(daily_all) - published$mae[match(names(daily_all), published$date)])) < 1e-10)
  }
  for (band in bands) {
    s <- day_scores[day_scores$band == band, ]
    stopifnot(all(is.finite(s$gain)))
    # Preserve gaps on the calendar when sampling blocks. An empty band-day
    # contributes no observations to a daily mean or a paired difference.
    ci <- block_ci(s$gain[match(dates, s$date)])
    summary_rows[[paste(method, band)]] <- data.frame(
      method = method, band = band, dates = nrow(s), pairs = sum(s$n),
      own_mae = mean(s$own_mae), neighbor_mae = mean(s$neighbor_mae),
      gain = mean(s$gain), lower_95 = ci[1], upper_95 = ci[2],
      mean_abs_forecast_revision = mean(s$abs_revision)
    )
  }
}
write.csv(do.call(rbind, summary_rows), "results/model_spread_gains.csv", row.names = FALSE)
write.csv(do.call(rbind, date_rows), "results/model_spread_daily.csv", row.names = FALSE)
write.csv(do.call(rbind, moderation_rows), "results/model_spread_moderation.csv", row.names = FALSE)
