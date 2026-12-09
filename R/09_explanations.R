# Explain the selected primary models using their July–October development fits.
suppressPackageStartupMessages({
  library(ggplot2)
  library(mgcv)
})
dir.create("figures", showWarnings = FALSE)
labels <- c(iv_pp = "Own IV", is_put = "Put indicator", log_moneyness = "Log moneyness",
            T = "Time to expiry", rel_spread = "Relative spread", interp_gap = "Interpolation correction",
            neighbor_slope = "Neighbor slope", bracket_width = "Bracket width")
variables <- names(labels)
continuous <- setdiff(variables, "is_put")
write_output <- function(x, name) {
  write.csv(x, file.path("results", paste0(name, ".csv")), row.names = FALSE, na = "")
}
style <- theme_bw(base_size = 10, base_family = "sans") +
  theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = "#E4EAEB", linewidth = 0.30),
        strip.background = element_rect(fill = "#EDF3F3", colour = "#CAD8D9", linewidth = .40),
        strip.text = element_text(size = 9, colour = "#1E4345", face = "bold", lineheight = .96),
        axis.text = element_text(size = 8.5, colour = "#293B3C"),
        axis.title = element_text(size = 9.5), legend.title = element_blank(),
        legend.position = "bottom", plot.margin = margin(4, 8, 4, 3))

# Each slope is the fitted change in the response in IV percentage points
# per one development SD of its predictor, holding the other predictors fixed.
ridge <- read.csv("results/ridge_coefficients.csv", stringsAsFactors = FALSE)
coefs <- function(features) {
  block <- ridge[ridge$features == features, ]
  setNames(block$coefficient_per_sd, block$variable)[variables]
}
ridge_table <- data.frame(variable = variables, label = unname(labels),
                          own = unname(coefs("Own")), neighbors = unname(coefs("Neighbors")))
stopifnot(!anyNA(ridge_table$neighbors), sum(is.na(ridge_table$own)) == 3L)
write_output(ridge_table, "ridge_standardized")

# The displays for tuning reuse scores from the original expanding validation
# windows. Each validation date has equal weight even when months differ in size.
validation <- read.csv("results/validation.csv", stringsAsFactors = FALSE)
validation <- validation[validation$method == "Ridge", ]
validation$date_loss_sum <- validation$mae * validation$n_dates
ridge_cv <- aggregate(cbind(date_loss_sum, n_dates) ~ features + value, validation, sum)
ridge_cv$mae <- ridge_cv$date_loss_sum / ridge_cv$n_dates
ridge_cv$selected <- ave(ridge_cv$mae, ridge_cv$features, FUN = function(v) v == min(v)) == 1
write_output(ridge_cv[c("features", "value", "n_dates", "mae", "selected")], "ridge_validation")
ridge_cv$model <- factor(ridge_cv$features, levels = c("Own", "Neighbors"),
                         labels = c("Own only", "With neighbors"))
plot_ridge <- ggplot(ridge_cv, aes(x = value, y = mae, colour = model, linetype = model)) +
  geom_line(linewidth = .60) + geom_point(size = 1.9) +
  geom_point(data = ridge_cv[ridge_cv$selected, ], shape = 1, size = 4) +
  scale_x_log10(breaks = sort(unique(ridge_cv$value)),
                labels = function(v) format(v, scientific = FALSE, trim = TRUE, drop0trailing = TRUE)) +
  scale_colour_manual(values = c("Own only" = "#B55F21", "With neighbors" = "#006C68")) +
  labs(x = "Ridge penalty (log scale)", y = "Validation MAE (IV points)") +
  style + theme(legend.margin = margin(-4, 0, 0, 0))
ggsave("figures/ridge_validation.png", plot_ridge, width = 5.1, height = 2.35,
       units = "in", dpi = 280, bg = "white")


panel <- readRDS("build/panel.rds")
development <- panel[panel$target_date < as.Date("2022-11-01"), variables, drop = FALSE]
rm(panel)
gam <- readRDS("build/gam_neighbors.rds")
sm <- summary(gam)$s.table
stopifnot(identical(rownames(sm), paste0("s(", continuous, ")")), nrow(development) == 175771L)
# Smooths are additive; the fixed values of other predictors do not affect a
# term's curve. Evaluate the stored cubic spline directly on the display grid.
reference <- as.data.frame(lapply(development, median))
reference$is_put <- 0
plot_units <- c(iv_pp = 1, log_moneyness = 1, T = 1, rel_spread = 100, interp_gap = 1,
                neighbor_slope = 1, bracket_width = 100)
strip_labels <- c(iv_pp = "Own IV\n(IV points)", log_moneyness = "Log moneyness\n[log(K/F)]",
                  T = "Time to expiry\n(years)", rel_spread = "Relative spread\n(% of midpoint)",
                  interp_gap = "Neighbor correction\n(IV points)", neighbor_slope = "Neighbor slope\n(IV pts / 1% spot)",
                  bracket_width = "Bracket width\n(% of spot)")
grids <- vector("list", length(continuous))
summaries <- vector("list", length(continuous))
for (j in seq_along(continuous)) {
  variable <- continuous[j]
  qs <- unname(quantile(development[[variable]], c(.02, .05, .95, .98)))
  grid <- sort(unique(c(seq(qs[1], qs[4], length.out = 151), qs)))
  at <- reference[rep(1L, length(grid)), , drop = FALSE]
  at[[variable]] <- grid
  term <- paste0("s(", variable, ")")
  prediction <- predict(gam, newdata = at, type = "terms", terms = term,
                        se.fit = TRUE, discrete = FALSE)
  effect <- as.numeric(prediction$fit[, term])
  se <- as.numeric(prediction$se.fit[, term])
  grids[[j]] <- data.frame(variable = variable, x = grid, x_display = grid * plot_units[[variable]],
                           effect = effect, se = se, lower = effect - qnorm(.975) * se,
                           upper = effect + qnorm(.975) * se)
  summaries[[j]] <- data.frame(variable = variable, label = unname(labels[variable]), edf = sm[term, "edf"],
             predictor_p05 = qs[2], predictor_p95 = qs[3], effect_p05 = effect[match(qs[2], grid)],
             effect_p95 = effect[match(qs[3], grid)], min_effect = min(effect), max_effect = max(effect))
}
curves <- do.call(rbind, grids)
curve_summary <- do.call(rbind, summaries)
stopifnot(!anyNA(curves), all(curves$lower <= curves$effect & curves$effect <= curves$upper))
write_output(curve_summary, "gam_smooth_summary")
write_output(curves, "gam_smooth_grid")
curves$term <- factor(strip_labels[curves$variable], levels = unname(strip_labels[continuous]))
plot_gam <- ggplot(curves, aes(x = x_display, y = effect)) +
  geom_hline(yintercept = 0, colour = "#627477", linetype = "dashed", linewidth = .32) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "#BBDDD9", alpha = .9) +
  geom_line(colour = "#005C59", linewidth = .65) +
  facet_wrap(~term, scales = "free", ncol = 4) +
  scale_x_continuous(breaks = function(limits) pretty(limits, n = 3)) +
  scale_y_continuous(breaks = function(limits) pretty(limits, n = 4)) +
  labs(x = "Predictor value (development 2nd–98th percentiles)",
       y = "Centered effect on next-day IV change (IV points)") + style
ggsave("figures/gam_partial_effects.png", plot_gam, width = 7.45, height = 4.4,
       units = "in", dpi = 280, bg = "white")

# ranger permutes each feature in each final tree's out-of-bag development
# observations and averages the increase in squared prediction error.
# Missing cells correspond to variables absent from the own-only fit.
importance <- function(features) {
  forest <- readRDS(file.path("build", paste0("forest_", features, ".rds")))
  stopifnot(identical(forest$importance.mode, "permutation"), forest$num.trees == 100L)
  forest$variable.importance[variables]
}
forest_table <- data.frame(variable = variables, label = unname(labels),
        own = unname(importance("own")), neighbors = unname(importance("neighbors")))
stopifnot(!anyNA(forest_table$neighbors), sum(is.na(forest_table$own)) == 3L)
write_output(forest_table, "forest_importance")
ord <- order(forest_table$neighbors)
both <- rbind(data.frame(label = forest_table$label, value = forest_table$own, model = "Own only"),
              data.frame(label = forest_table$label, value = forest_table$neighbors, model = "With neighbors"))
both <- both[is.finite(both$value), ]
both$position <- match(both$label, forest_table$label[ord]) + ifelse(both$model == "Own only", .13, -.13)
plot_forest <- ggplot(both, aes(x = value, y = position, colour = model, shape = model)) +
  geom_vline(xintercept = 0, colour = "#64797B", linewidth = .4) +
  geom_point(size = 2.6) +
  scale_y_continuous(breaks = seq_along(ord), labels = forest_table$label[ord]) +
  scale_colour_manual(values = c("Own only" = "#B55F21", "With neighbors" = "#006C68")) +
  scale_shape_manual(values = c("Own only" = 17, "With neighbors" = 16)) +
  labs(x = "Increase in out-of-bag MSE (squared IV points)", y = NULL) +
  style + theme(panel.grid.major.y = element_line(colour = "#E3EAEB", linewidth = .3),
                legend.margin = margin(-3, 0, 0, 0), axis.text.y = element_text(size = 9))
ggsave("figures/forest_importance.png", plot_forest, width = 6.9, height = 2.8,
       units = "in", dpi = 280, bg = "white")
print(ridge_table, row.names = FALSE)
print(curve_summary, row.names = FALSE)
print(forest_table, row.names = FALSE)
