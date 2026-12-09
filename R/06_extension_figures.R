# Paired reduction in daily MAE from the spread-conditioned shrinkage rule.
# R/05_triplets.R supplies the evaluated contrasts and bootstrap limits.
suppressPackageStartupMessages(library(ggplot2))

contrasts <- read.csv("results/triplet_contrasts.csv", stringsAsFactors = FALSE)
gains <- subset(contrasts, reference == "Persistence" & candidate == "Spread shrinkage")
bands <- c("Wide", "Middle", "Narrow", "All")
outcomes <- c("Local gap", "Contract IV")
stopifnot(nrow(gains) == 8L, !anyDuplicated(gains[c("band", "outcome")]),
          setequal(gains$band, bands), setequal(gains$outcome, outcomes),
          all(is.finite(as.matrix(gains[c("mean_gain", "lower_95", "upper_95")]))),
          all(gains$lower_95 <= gains$upper_95))

gains$band_row <- match(gains$band, bands)
gains$outcome <- factor(gains$outcome, levels = outcomes,
                       labels = c("Local gap", "Whole-contract IV"))
gains$combined <- gains$band == "All"
ink <- "#223438"
panel_colours <- c("Local gap" = "#00685D", "Whole-contract IV" = "#8A5229")
iv_labels <- function(x) {
  vapply(x, function(value) {
    if (is.na(value)) return(NA_character_)
    if (abs(value) < 1e-10) return("0")
    format(value, digits = 2, scientific = FALSE, trim = TRUE)
  }, character(1))
}

gain_plot <- ggplot(gains, aes(y = band_row, colour = outcome)) +
  geom_hline(yintercept = 3.5, linewidth = 0.32, colour = "#D5DFDF") +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.45, colour = "#637676") +
  geom_segment(aes(x = lower_95, xend = upper_95, yend = band_row), linewidth = 0.85) +
  geom_segment(aes(x = lower_95, xend = lower_95, y = band_row - 0.09, yend = band_row + 0.09),
               linewidth = 0.55) +
  geom_segment(aes(x = upper_95, xend = upper_95, y = band_row - 0.09, yend = band_row + 0.09),
               linewidth = 0.55) +
  geom_point(aes(x = mean_gain, shape = combined), size = 2.9) +
  facet_wrap(vars(outcome), scales = "free_x", nrow = 1) +
  scale_shape_manual(values = c("FALSE" = 16, "TRUE" = 18)) +
  scale_colour_manual(values = panel_colours) +
  scale_y_continuous(breaks = seq_along(bands), labels = c("Wide", "Middle", "Narrow", "All triplets"),
                     limits = c(0.65, 4.35), expand = expansion(mult = 0)) +
  scale_x_continuous(breaks = function(limits) pretty(limits, n = 3),
                     labels = iv_labels, expand = expansion(mult = 0.10)) +
  labs(x = "MAE reduction versus persistence (IV percentage points)", y = NULL) +
  theme_minimal(base_size = 11, base_family = "sans") +
  theme(legend.position = "none", strip.text = element_text(face = "bold", colour = ink, size = 11),
        panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(linewidth = 0.28, colour = "#DFE6E6"),
        panel.spacing.x = grid::unit(1.1, "lines"),
        axis.text = element_text(colour = ink, size = 9.5),
        axis.title.x = element_text(colour = ink, size = 10, margin = margin(t = 8)),
        plot.margin = margin(4, 13, 5, 4))
dir.create("figures", showWarnings = FALSE)
ggsave("figures/spread_shrinkage_gain.png", plot = gain_plot, width = 7, height = 2.9,
       units = "in", dpi = 240, bg = "white")
