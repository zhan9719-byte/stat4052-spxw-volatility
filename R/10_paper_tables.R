# Paper tables for the pre-November training population and retrospective model comparisons.
panel <- readRDS("build/panel.rds")
development <- panel[panel$target_date < as.Date("2022-11-01"), ]
stopifnot(nrow(development) == 175771L, max(development$target_date) < as.Date("2022-11-01"))

dictionary <- data.frame(
  role = c("Response", rep("Own", 5), rep("Neighbor", 3)),
  variable = c("delta_iv", "iv_pp", "is_put", "log_moneyness", "T",
               "rel_spread", "interp_gap", "bracket_width", "neighbor_slope"),
  label = c("Next-day IV change", "Current IV", "Option type", "Log moneyness",
            "Time to expiry", "Relative spread", "Interpolation correction",
            "Bracket width", "Neighbor slope"),
  definition = c("Next close IV minus current IV", "Central contract at today's close",
                 "Put = 1, call = 0", "Log of strike divided by the forward price",
                 "Calendar days to expiry divided by 365",
                 "Ask minus bid, divided by their midpoint",
                 "Interpolated neighbor IV minus central IV",
                 "Distance between flank strikes divided by the index close",
                 "IV rise from lower to upper strike per 1% of the index close"),
  unit = c("IV points", "IV points", "Indicator", "Log ratio", "Years", "%",
           "IV points", "% of index", "IV points per 1%"),
  stringsAsFactors = FALSE
)
stopifnot(all(dictionary$variable %in% names(development)))
# Relative spreads and widths are fitted as proportions; display them as percentages.
multipliers <- c(rel_spread = 100, bracket_width = 100)
display_digits <- c(delta_iv = 3L, iv_pp = 2L, is_put = 1L, log_moneyness = 3L,
                    T = 3L, rel_spread = 2L, interp_gap = 4L, bracket_width = 2L,
                    neighbor_slope = 3L)
distribution_summary <- function(variable) {
  x <- development[[variable]]
  stopifnot(all(is.finite(x)))
  if (variable == "is_put") return(sprintf("%.1f%% put", 100 * mean(x)))
  if (variable %in% names(multipliers)) x <- x * multipliers[[variable]]
  q <- unname(quantile(x, probs = c(.5, .25, .75)))
  d <- display_digits[[variable]]
  q[round(q, d) == 0] <- 0
  values <- formatC(q, format = "f", digits = d)
  sprintf("%s [%s, %s]", values[1], values[2], values[3])
}
dictionary$development_summary <- vapply(dictionary$variable, distribution_summary, character(1))
write.csv(dictionary, "results/paper_variables.csv", row.names = FALSE)

moves <- development$delta_iv
sign_counts <- c(sum(moves < 0), sum(moves == 0), sum(moves > 0))
sign_table <- data.frame(category = c("Negative", "Zero", "Positive"), n = sign_counts,
                         percent = 100 * sign_counts / length(moves))
stopifnot(sum(sign_counts) == length(moves))
write.csv(sign_table, "results/response_sign.csv", row.names = FALSE)

# Descriptive paired comparisons of already-frozen forecasts. The candidate list is
# retrospective. The intervals do not adjust for noticing a best observed test model.
daily <- read.csv("results/daily_scores.csv", stringsAsFactors = FALSE)
daily$date <- as.Date(daily$date)
dates <- sort(unique(daily$date))
n_dates <- length(dates)
stopifnot(n_dates == 42L, !anyDuplicated(daily[c("date", "method", "features")]))
get_scores <- function(method, features) {
  d <- daily[daily$method == method & daily$features == features, ]
  d <- d[order(d$date), ]
  stopifnot(identical(d$date, dates), sum(d$n) == 84362L)
  d$mae
}
series <- list("Persistence" = get_scores("Persistence", "Benchmark"),
               "Ridge + neighbors" = get_scores("Ridge", "Neighbors"),
               "Ridge, own" = get_scores("Ridge", "Own"),
               "Random forest, own" = get_scores("Random forest", "Own"),
               "GAM, own" = get_scores("GAM", "Own"))
# Match the circular five-session block design and seed of R/03_results.R.
block_size <- 5L
n_draws <- 10000L
set.seed(4052)
index <- replicate(n_draws, {
  starts <- sample.int(n_dates, ceiling(n_dates / block_size), replace = TRUE)
  indices <- as.vector(outer(0:(block_size - 1L), starts - 1L, "+"))
  1L + indices[seq_len(n_dates)] %% n_dates
})
comparisons <- data.frame(
  reference = c("Ridge + neighbors", "Ridge, own", "GAM, own", "Persistence", "Persistence"),
  candidate = c(rep("Random forest, own", 4), "Ridge + neighbors"), stringsAsFactors = FALSE)
contrast <- function(reference, candidate) {
  delta <- series[[reference]] - series[[candidate]]
  ci <- unname(quantile(colMeans(matrix(delta[index], nrow = n_dates)), c(.025, .975)))
  data.frame(reference = reference, candidate = candidate, gain = mean(delta),
             lower_95 = ci[1], upper_95 = ci[2], dates = n_dates, days_improved = sum(delta > 0))
}
contrasts <- do.call(rbind, Map(contrast, comparisons$reference, comparisons$candidate))
write.csv(contrasts, "results/paper_fit_contrasts.csv", row.names = FALSE)
print(dictionary[c("label", "unit", "development_summary")], row.names = FALSE)
print(sign_table, row.names = FALSE)
print(contrasts, row.names = FALSE)
