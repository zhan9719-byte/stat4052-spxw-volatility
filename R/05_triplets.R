# Follow the two strikes selected at today's close through the next session.
# Next-day flank quotes enter outcome construction only.
panel <- readRDS("build/panel.rds")
q <- read.csv("data/processed/spxw_quotes.csv.gz", stringsAsFactors = FALSE)
q$date <- as.Date(q$date)
q <- q[order(q$date, q$expiration, q$type, q$K),
       c("date", "expiration", "type", "K", "contract", "vendor_iv")]
key <- function(date, contract) paste(as.integer(date), contract, sep = "|")
q_key <- key(q$date, q$contract)
stopifnot(!anyDuplicated(q_key))
center <- match(key(panel$date, panel$contract), q_key)
left <- center - 1L
right <- center + 1L
stopifnot(!anyNA(center), all(left >= 1L), all(right <= nrow(q)))
for (flank in list(left, right)) {
  stopifnot(all(q$date[flank] == panel$date),
            all(q$expiration[flank] == as.character(panel$expiration)),
            all(q$type[flank] == panel$type))
}
stopifnot(all(q$K[left] < panel$K & panel$K < q$K[right]))
w <- (panel$K - q$K[left]) / (q$K[right] - q$K[left])
n_today <- 100 * ((1 - w) * q$vendor_iv[left] + w * q$vendor_iv[right])
g_today <- panel$iv_pp - n_today
stopifnot(max(abs(g_today + panel$interp_gap)) < 1e-10)
next_center <- match(key(panel$target_date, panel$contract), q_key)
next_left <- match(key(panel$target_date, q$contract[left]), q_key)
next_right <- match(key(panel$target_date, q$contract[right]), q_key)
complete <- !is.na(next_left) & !is.na(next_right)
stopifnot(!anyNA(next_center))
n_next <- 100 * ((1 - w) * q$vendor_iv[next_left] + w * q$vendor_iv[next_right])
trip <- data.frame(date = panel$target_date, rel_spread = panel$rel_spread,
                   g = g_today, next_g = 100 * q$vendor_iv[next_center] - n_next,
                   delta_v = panel$delta_iv, delta_n = n_next - n_today)[complete, ]
trip$delta_g <- trip$next_g - trip$g
stopifnot(!anyNA(trip), max(abs(trip$delta_v - trip$delta_n - trip$delta_g)) < 1e-10)

# Development and retrospective diagnostics use the same units and date weights.
save_table <- function(x, name) {
  write.csv(x, file.path("results", paste0("triplet_", name, ".csv")), row.names = FALSE)
}
mean_daily <- function(x, date) mean(tapply(x, date, mean))
cutoff <- as.Date("2022-11-01")
cohorts <- lapply(c("Development", "Retrospective"), function(period) {
  before <- period == "Development"
  p <- panel[(panel$target_date < cutoff) == before, ]
  t <- trip[(trip$date < cutoff) == before, ]
  # Moving from persistence to interpolation shifts the prediction by interp_gap.
  stopifnot(all(abs(abs(p$delta_iv) - abs(p$delta_iv - p$interp_gap)) <=
                abs(p$interp_gap) + 1e-12))
  data.frame(period = period, dates = length(unique(t$date)), main_pairs = nrow(p),
             triplets = nrow(t), retained_pct = 100 * nrow(t) / nrow(p),
             contract_move_abs = mean_daily(abs(t$delta_v), t$date),
             neighbor_move_abs = mean_daily(abs(t$delta_n), t$date),
             gap_change_abs = mean_daily(abs(t$delta_g), t$date),
             main_abs_gap_bound = mean_daily(abs(p$interp_gap), p$target_date),
             main_persistence_mae = mean_daily(abs(p$delta_iv), p$target_date))
})
save_table(do.call(rbind, cohorts), "cohort")

train <- trip[trip$date < cutoff, ]
test <- trip[trip$date >= cutoff, ]
stopifnot(nrow(train) == 167665L, nrow(test) == 79706L, length(unique(train$date)) == 84L,
          length(unique(test$date)) == 42L, max(train$date) < min(test$date))
cuts <- unname(quantile(train$rel_spread, c(1/3, 2/3), type = 7))
bounds <- c(-Inf, cuts, Inf)
bands <- c("Narrow", "Middle", "Wide")
assign_band <- function(x) as.character(cut(x, bounds, labels = bands, right = TRUE))
train$band <- assign_band(train$rel_spread)
test$band <- assign_band(test$rel_spread)

# Minimizing sum_d mean_{i in d} |next_g - rho*g| is a scalar LAD problem.
# Rows with zero origin gap have rho-independent loss. For all other rows the
# loss is proportional to a weighted absolute deviation of next_g/g from rho.
fit_rho <- function(d) {
  date_counts <- ave(rep(1, nrow(d)), d$date, FUN = sum)
  informative <- d$g != 0
  if (!any(informative)) stop("All origin deviations are zero.")
  ratio <- d$next_g[informative] / d$g[informative]
  mass <- abs(d$g[informative]) / date_counts[informative]
  o <- order(ratio)
  midpoint <- which(cumsum(mass[o]) >= sum(mass)/2)[1L]
  rho <- max(0, min(1, ratio[o][midpoint]))
  daily_loss <- function(r) mean_daily(abs(d$next_g - r * d$g), d$date)
  stopifnot(daily_loss(rho) <= min(daily_loss(0), daily_loss(1)) + 1e-12)
  rho
}
band_names <- c("All", bands)
train_groups <- c(list(All = train), split(train, factor(train$band, levels = bands)))
rho <- vapply(train_groups, fit_rho, numeric(1))
weights <- data.frame(band = band_names, train_pairs = vapply(train_groups, nrow, integer(1)),
                      lower_rel_spread = c(0, 0, cuts), upper_rel_spread = c(Inf, cuts, Inf),
                      rho = unname(rho))
weights$upper_cut_exact <- sprintf("%a", weights$upper_rel_spread)
save_table(weights, "weights")

# One trained rule, two forecast tasks. A change in the contract's forecast is
# (rho - 1)*g with its neighbors' future level held at today's interpolant.
rule <- list(Persistence = 1, Interpolation = 0,
             "Global shrinkage" = rho[["All"]], "Spread shrinkage" = unname(rho[test$band]))
loss_rows <- list()
for (method in names(rule)) {
  pred_g <- rule[[method]] * test$g
  errors <- list("Local gap" = abs(test$next_g - pred_g),
                 "Contract IV" = abs(test$delta_v - (pred_g - test$g)))
  for (outcome in names(errors)) {
    for (band in band_names) {
      keep <- if (band == "All") rep(TRUE, nrow(test)) else test$band == band
      by_date <- split(errors[[outcome]][keep], test$date[keep])
      loss_rows[[length(loss_rows) + 1L]] <- data.frame(
        date = as.Date(names(by_date)), band = band, outcome = outcome, method = method,
        n = lengths(by_date), mae = vapply(by_date, mean, numeric(1)))
    }
  }
}
daily <- do.call(rbind, loss_rows)
save_table(daily, "daily")
dates <- sort(unique(test$date))
stopifnot(!anyDuplicated(daily[c("date", "band", "outcome", "method")]),
          sum(daily$band == "All") == length(dates) * length(rule) * 2L)
score_groups <- split(daily, daily[c("band", "outcome", "method")], drop = TRUE)
scores <- do.call(rbind, lapply(score_groups, function(d) {
  data.frame(band = d$band[1L], outcome = d$outcome[1L], method = d$method[1L],
             dates = nrow(d), pairs = sum(d$n), mae = mean(d$mae))
}))
save_table(scores, "scores")

# Bootstrap time blocks rather than individual quotes. Share the same draws
# for all paired contrasts, including comparisons within spread bands.
block <- 5L
draws <- 10000L
set.seed(4052)
n_days <- length(dates)
draw_index <- replicate(draws, {
  starts <- sample.int(n_days, ceiling(n_days / block), replace = TRUE)
  indices <- as.vector(outer(0:(block - 1L), starts - 1L, "+")) %% n_days + 1L
  indices[seq_len(n_days)]
})
comparisons <- combn(names(rule), 2L, simplify = FALSE)
contrasts <- list()
for (band in band_names) {
  for (outcome in c("Local gap", "Contract IV")) {
    cell <- daily[daily$band == band & daily$outcome == outcome, ]
    for (methods in comparisons) {
      ref <- cell[cell$method == methods[1L], ]
      alt <- cell[cell$method == methods[2L], ]
      stopifnot(identical(ref$date, alt$date), identical(ref$n, alt$n))
      gain <- ref$mae - alt$mae
      # An empty band-day has no subgroup MAE. Resample the common calendar
      # so adjacent sessions stay adjacent, then average observed subgroup days.
      calendar_gain <- gain[match(dates, ref$date)]
      resampled <- colMeans(matrix(calendar_gain[draw_index], nrow = n_days), na.rm = TRUE)
      stopifnot(all(is.finite(resampled)))
      interval <- quantile(resampled, c(0.025, 0.975), names = FALSE)
      contrasts[[length(contrasts) + 1L]] <- data.frame(
        band = band, outcome = outcome, reference = methods[1L], candidate = methods[2L],
        mean_gain = mean(gain), lower_95 = interval[1L], upper_95 = interval[2L],
        days_improved = sum(gain > 0))
    }
  }
}
save_table(do.call(rbind, contrasts), "contrasts")
print(do.call(rbind, cohorts), row.names = FALSE)
print(weights, row.names = FALSE)
print(scores[scores$band == "All", ], row.names = FALSE)
