# Run from the project root after 02_models.R.
suppressPackageStartupMessages(library(ggplot2))

dir.create("figures", showWarnings = FALSE)
save_table <- function(x, filename) {
  write.csv(x, file.path("results", filename), row.names = FALSE)
}
save_figure <- function(plot, filename, height) {
  ggsave(file.path("figures", filename), plot = plot, width = 7.15,
         height = height, units = "in", dpi = 220, bg = "white")
}
chart_theme <- theme_minimal(base_family = "sans", base_size = 10) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "#E2E7EC", linewidth = 0.3),
        axis.title = element_text(colour = "#222D38", size = 10),
        axis.text = element_text(colour = "#243341", size = 9),
        plot.margin = margin(7, 13, 4, 5))

# Descriptive percentiles weight each development-set contract/date pair equally.
panel <- readRDS("build/panel.rds")
development <- panel[panel$target_date < as.Date("2022-11-01"), ]
training_scale <- do.call(rbind, lapply(c("interp_gap", "delta_iv"), function(name) {
  values <- abs(development[[name]])
  data.frame(variable = name, pairs = length(values), median_abs_pp = median(values),
             p90_abs_pp = unname(quantile(values, 0.9)))
}))
save_table(training_scale, "training_scale.csv")
rm(panel, development)

scores <- read.csv("results/daily_scores.csv", stringsAsFactors = FALSE)
scores$date <- as.Date(scores$date)
models <- c("Ridge", "GAM", "Random forest")
variants <- c("Own", "Neighbors")
benchmarks <- c("Persistence", "Interpolation")
expected <- rbind(expand.grid(method = models, features = variants,
                              stringsAsFactors = FALSE),
                  data.frame(method = benchmarks, features = "Benchmark"))
key <- function(method, features) paste(method, features, sep = "/")
scores$key <- key(scores$method, scores$features)
dates <- sort(unique(scores$date))
stopifnot(!anyNA(scores), !anyDuplicated(scores[c("date", "key")]),
          setequal(scores$key, key(expected$method, expected$features)),
          all(scores$mae >= 0), all(is.finite(scores$mae)), all(scores$n > 0),
          all(scores$date >= as.Date("2022-11-01")), all(scores$date <= as.Date("2022-12-30")),
          length(dates) == 42, nrow(scores) == nrow(expected) * length(dates))
get_series <- function(method, features) {
  s <- scores[scores$key == key(method, features), ]
  s <- s[match(dates, s$date), ]
  stopifnot(identical(s$date, dates))
  s
}
reference <- get_series("Persistence", "Benchmark")
stopifnot(sum(reference$n) == 84362)
series <- lapply(seq_len(nrow(expected)), function(i) {
  s <- get_series(expected$method[i], expected$features[i])
  stopifnot(identical(s$n, reference$n))
  s$mae
})
names(series) <- key(expected$method, expected$features)
ranking <- transform(expected, mean_daily_mae = unname(vapply(series, mean, numeric(1))),
                     dates = length(dates), contracts_date_pairs = sum(reference$n))
ranking$rank <- rank(ranking$mean_daily_mae, ties.method = "min")
ranking <- ranking[order(ranking$rank), ]
save_table(ranking, "test_ranking.csv")

# Resample the same trading-date indices for all comparisons. Wrapping includes
# every possible start date; truncate the last block to obtain exactly 42 days.
set.seed(4052)
block_size <- 5L
draws <- 10000L
blocks_per_draw <- ceiling(length(dates) / block_size)
boot_indices <- replicate(draws, {
  starts <- sample.int(length(dates), blocks_per_draw, replace = TRUE)
  unlist(lapply(starts, function(i) (i - 1L + seq_len(block_size) - 1L) %% length(dates) + 1L),
         use.names = FALSE)[seq_along(dates)]
})
compare_series <- function(baseline, candidate) {
  difference <- baseline - candidate
  resampled <- matrix(difference[boot_indices], nrow = length(dates))
  interval <- quantile(colMeans(resampled), c(0.025, 0.975), names = FALSE)
  data.frame(mean_gain = mean(difference),
             pct_gain = 100 * mean(difference) / mean(baseline),
             days_improved = sum(difference > 0), days_tied = sum(difference == 0),
             dates = length(difference), lower_95 = interval[1], upper_95 = interval[2])
}
contrasts <- do.call(rbind, lapply(models, function(method) {
  own <- series[[key(method, "Own")]]
  neighbor <- series[[key(method, "Neighbors")]]
  data.frame(method = method, own_mae = mean(own), neighbor_mae = mean(neighbor),
             compare_series(own, neighbor))
}))
save_table(contrasts, "neighbor_contrasts.csv")
alternatives <- ranking[ranking$method != "Persistence", c("method", "features")]
vs_persistence <- do.call(rbind, lapply(seq_len(nrow(alternatives)), function(i) {
  candidate <- series[[key(alternatives$method[i], alternatives$features[i])]]
  cbind(alternatives[i, ], compare_series(reference$mae, candidate))
}))
save_table(vs_persistence, "persistence_contrasts.csv")

daily <- do.call(rbind, lapply(models, function(method) {
  own <- series[[key(method, "Own")]]
  neighbors <- series[[key(method, "Neighbors")]]
  data.frame(date = dates, method = method, own_mae = own, neighbor_mae = neighbors,
             gain = own - neighbors)
}))
save_table(daily, "daily_neighbor_gain.csv")

feature_colors <- c(Own = "#50677C", Neighbors = "#00685D", Benchmark = "#925321")
ranking$label <- with(ranking,
                      ifelse(features == "Benchmark", method,
                             paste(method, ifelse(features == "Own", "/ own", "/ own + neighbors"))))
ranking$label <- factor(ranking$label, levels = rev(ranking$label))
xrange <- range(ranking$mean_daily_mae)
span <- max(diff(xrange), 0.01)
mae_plot <- ggplot(ranking, aes(mean_daily_mae, label)) +
  geom_segment(aes(x = xrange[1] - 0.14 * span, xend = mean_daily_mae, yend = label),
               colour = "#D9E3E8", linewidth = 0.6) +
  geom_point(aes(colour = features, shape = features), size = 2.8, show.legend = FALSE) +
  geom_text(aes(label = sprintf("%.5f", mean_daily_mae)),
            nudge_x = span * 0.035, hjust = 0, colour = "#243341", size = 3.05) +
  scale_color_manual(values = feature_colors) +
  scale_shape_manual(values = c(Own = 16, Neighbors = 17, Benchmark = 15)) +
  scale_x_continuous(expand = expansion(mult = c(0.01, 0.0)),
                     limits = c(xrange[1] - 0.14 * span, xrange[2] + 0.27 * span)) +
  labs(x = "Mean daily absolute error (IV percentage points)", y = NULL) +
  chart_theme + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 9.4))
save_figure(mae_plot, "test_mae.png", 3.25)

daily$method <- factor(daily$method, levels = models)
gain_plot <- ggplot(daily, aes(date, gain)) +
  geom_hline(yintercept = 0, colour = "#495965", linetype = "dashed", linewidth = 0.4) +
  geom_line(colour = "#00685D", linewidth = 0.55) +
  geom_point(size = 1.1, colour = "#00685D") +
  facet_grid(rows = vars(method)) +
  scale_x_date(date_breaks = "2 weeks", date_labels = "%b %d",
               expand = expansion(mult = 0.02)) +
  labs(x = "Target trading date, 2022", y = "Own MAE minus neighbor MAE (IV points)") +
  chart_theme +
  theme(strip.text.y = element_text(angle = 0, size = 9.5, face = "bold"),
        panel.spacing.y = grid::unit(0.7, "lines"))
save_figure(gain_plot, "daily_neighbor_gain.png", 3.85)
