# Bind aggregate results to the report and print the document locally in Chromium.
options(OutDec = ".")
read_result <- function(name) read.csv(file.path("results", paste0(name, ".csv")), check.names = FALSE)
ranking <- read_result("test_ranking")
contrast <- read_result("neighbor_contrasts")
tuning <- read_result("tuning_choices")
escape <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub('"', "&quot;", x, fixed = TRUE)
}
f <- function(x, digits = 3L) formatC(x, digits = digits, format = "f")
table_html <- function(headers, data, numeric_columns = integer()) {
  cells <- function(x, tag) paste0("<tr>", paste0("<", tag, ifelse(seq_along(x) %in% numeric_columns, ' class="num"', ""),
    ">", escape(x), "</", tag, ">", collapse = ""), "</tr>")
  paste0("<table><thead>", cells(headers, "th"), "</thead><tbody>",
    paste(apply(as.matrix(data), 1, cells, tag = "td"), collapse = ""), "</tbody></table>")
}
models <- c("Ridge", "GAM", "Random forest")
mae <- function(model, feature) {
  answer <- ranking$mean_daily_mae[ranking$method == model & ranking$features == feature]
  stopifnot(length(answer) == 1L)
  answer
}
authors <- Sys.getenv("SPXW_AUTHORS", unset = "Xuanrui Zhang, Shiyu Kang, Davis Scheskie, David Kim")
authors <- escape(authors)
repo <- Sys.getenv("SPXW_REPO_URL")
if (nzchar(repo) && !grepl("^https://github[.]com/[A-Za-z0-9-]+/[A-Za-z0-9_.-]+/?$", repo)) stop("Invalid GitHub repository URL")
repo_line <- if (nzchar(repo)) paste0('Code is available at <a href="', escape(repo), '">', escape(repo), '</a>.') else
  "The accompanying project contains the analysis code. A GitHub URL has yet to be supplied for this coursework."
stopifnot(nrow(ranking) == 8L, nrow(contrast) == 3L)
contrast <- contrast[match(models, contrast$method), ]
gain_table <- table_html(c("Method", "Own MAE", "With neighbors", "Mean gain", "95% interval", "Days improved"),
  data.frame(models, f(contrast$own_mae,4), f(contrast$neighbor_mae,4), f(contrast$mean_gain,4),
    paste0("[", f(contrast$lower_95,4), ", ", f(contrast$upper_95,4), "]"),
    paste0(contrast$days_improved, "/", contrast$dates)), 2:6)
sources <- paste(readLines("report/report.html.in", encoding = "UTF-8"), collapse = "\n")
html <- paste0('<!doctype html><html lang="en"><head><meta charset="UTF-8"><meta name="author" content="', authors, '"><title>Do neighboring option quotes improve forecasts of next-day implied volatility?</title><style>',
  paste(readLines("report/style.css"), collapse = "\n"), '</style></head><body>', sources, '</body></html>')
val <- read_result("validation")
baseline_val <- function(name) {
  x <- val[val$method == name, ]
  weighted.mean(x$mae, x$n_dates)
}
pooled <- function(model, variant, field) tuning[tuning$method == model & tuning$features == variant, field]
settings <- vapply(models, function(m) {
  a <- pooled(m, "Own", "value"); b <- pooled(m, "Neighbors", "value")
  paste0(pooled(m, "Own", "parameter"), " ", a, if (a != b) paste0(" / ", b) else "")
}, character(1))
tuning_table <- table_html(c("Method", "Chosen setting", "Own MAE", "With neighbors"),
  data.frame(models, settings, f(vapply(models, pooled, numeric(1), "Own", "mae"), 5),
    f(vapply(models, pooled, numeric(1), "Neighbors", "mae"), 5)), 3:4)
validation_note <- sprintf("Both feature sets selected the same setting within each method. Among fitted models, ridge with neighbors had the lowest validation MAE (%s). Across all forecasts, interpolation (%s) narrowly led persistence (%s) before the held-out period began.",
  f(pooled("Ridge", "Neighbors", "mae"), 5), f(baseline_val("Interpolation"), 5), f(baseline_val("Persistence"), 5))
pc <- read_result("persistence_contrasts")
rf <- pc[pc$method == "Random forest" & pc$features == "Own", ]
ranking_note <- sprintf("The fitted model with the lowest test error was the own-contract forest (%s). Its MAE exceeded persistence by %s points. For persistence error minus forest error, the 95%% paired interval was [%s, %s]. ", f(mae("Random forest","Own"), 5), f(-rf$mean_gain, 5), f(rf$lower_95, 5), f(rf$upper_95, 5))
contrast_note <- sprintf("Only ridge improved on average, by %s points (%s%%). Its interval crossed zero. Adding neighbors increased GAM error on %d of 42 days, and its entire interval favored the own-only fit. Forest gains were mixed and its interval also crossed zero.", f(contrast$mean_gain[1], 5), f(contrast$pct_gain[1], 3), contrast$dates[2] - contrast$days_improved[2] - contrast$days_tied[2])
co <- read_result("ridge_coefficients")
g <- co[co$features == "Neighbors" & co$variable == "interp_gap", ]
ridge_note <- sprintf("Holding the other predictors fixed, a one-standard-deviation larger interpolation correction (neighbor IV minus own IV, %s points) raised predicted change by just %s points.", f(g$training_sd,4), f(g$coefficient_per_sd,4))
# The same spread cutoffs and fixed forecasts are used by both retrospective analyses.
bands <- c("Narrow", "Middle", "Wide")
st <- read_result("model_spread_gains")
mod <- read_result("model_spread_moderation")
spread_matrix <- sapply(bands, function(band) {
  rows <- st[st$band == band, ]
  stopifnot(nrow(rows) == length(models))
  rows$gain[match(models, rows$method)]
})
model_spread_table <- table_html(c("Method", bands),
  data.frame(models, apply(spread_matrix, 2, function(x) sprintf("%+.5f", x))), 2:4)
iv_interval <- function(row, digits = 6L) {
  sprintf("[%s, %s]", f(row$lower_95, digits), f(row$upper_95, digits))
}
rows <- st[st$method == "GAM", ]
narrow <- rows[rows$band == "Narrow", ]
wide <- rows[rows$band == "Wide", ]
moderation_zero <- sum(mod$lower_95 <= 0 & mod$upper_95 >= 0)
model_count <- if (moderation_zero == nrow(mod)) "all three models" else sprintf("%d of three models", moderation_zero)
model_spread_note <- sprintf(paste(
  "Adding neighbors changed GAM predictions by %s points on average in the narrow band and %s in the wide band.",
  "The larger revisions did not produce a consistent gain.",
  "The paired wide-minus-narrow gain intervals included zero for %s on the %d dates with both bands."),
  f(narrow$mean_abs_forecast_revision, 4), f(wide$mean_abs_forecast_revision, 4), model_count, mod$dates[1])

cohort <- read_result("triplet_cohort")
train <- cohort[cohort$period == "Development", ]
test <- cohort[cohort$period == "Retrospective", ]
count <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
movement_note <- sprintf(paste(
  "Tracking both original neighbors retained %s of %s development pairs (%s%%) and %s of %s November–December pairs (%s%%).",
  "In the latter period the center and the neighbors’ line each moved about %s points per day in absolute terms.",
  "Their relative position moved only %s points."),
  count(train$triplets), count(train$main_pairs), f(train$retained_pct, 1), count(test$triplets), count(test$main_pairs),
  f(test$retained_pct, 1), f(test$contract_move_abs, 2), f(test$gap_change_abs, 4))
weights <- read_result("triplet_weights")
weights <- weights[match(c("All", bands), weights$band), ]
weight_note <- sprintf(paste(
  "The pooled estimate retained %s%% of today’s gap. Splitting at relative spreads of %s%% and %s%% gave retained fractions of %s%%, %s%% and %s%% in the narrow, middle and wide bands.",
  "Thus even the wide-band fit pulled most of the gap toward zero, while preserving a larger fraction than the narrow-band fit."),
  f(100 * weights$rho[1], 1), f(100 * weights$upper_rel_spread[2], 3), f(100 * weights$upper_rel_spread[3], 3),
  f(100 * weights$rho[2], 1), f(100 * weights$rho[3], 1), f(100 * weights$rho[4], 1))
scores <- read_result("triplet_scores")
scores <- scores[scores$band == "All", ]
rules <- c("Persistence", "Interpolation", "Global shrinkage", "Spread shrinkage")
get_maes <- function(outcome) {
  rows <- scores[scores$outcome == outcome, ]
  rows$mae[match(rules, rows$method)]
}
gap_maes <- get_maes("Local gap")
score_table <- table_html(c("Rule", "Local-gap MAE", "Whole-contract MAE"),
  data.frame(rules, f(gap_maes, 6), f(get_maes("Contract IV"), 6)), 2:3)
trip_contrasts <- read_result("triplet_contrasts")
trip_contrast <- function(outcome, reference = "Persistence", band = "All") {
  row <- trip_contrasts[trip_contrasts$outcome == outcome & trip_contrasts$band == band &
                        trip_contrasts$reference == reference & trip_contrasts$candidate == "Spread shrinkage", ]
  stopifnot(nrow(row) == 1L)
  row
}
local_gain <- trip_contrast("Local gap")
iv_gain <- trip_contrast("Contract IV")
zero_gain <- trip_contrast("Local gap", "Interpolation")
pooled_gain <- trip_contrast("Local gap", "Global shrinkage")
score_note <- sprintf(paste(
  "Relative to carrying today’s gap forward, spread shrinkage lowered local-gap MAE by %s points (%s%%), with a 95%% interval of %s. It improved on %d of %d dates.",
  "For the whole contract, its corresponding gain was %s points, interval %s, with improvement on %d dates."),
  f(local_gain$mean_gain, 6), f(100 * local_gain$mean_gain / gap_maes[1], 2), iv_interval(local_gain),
  local_gain$days_improved, test$dates, f(iv_gain$mean_gain, 6), iv_interval(iv_gain), iv_gain$days_improved)
increment_note <- sprintf(paste(
  "Most of the local gain already came from forecasting a zero gap. Learning separate retention fractions improved on zero by a further %s points (%s%%, 95%% interval %s).",
  "The gain over learning a single fraction was %s, interval %s."),
  f(zero_gain$mean_gain, 6), f(100 * zero_gain$mean_gain / gap_maes[2], 2), iv_interval(zero_gain), f(pooled_gain$mean_gain, 6), iv_interval(pooled_gain))
wide_local <- trip_contrast("Local gap", "Interpolation", "Wide")
spread_note <- sprintf(paste(
  "In every spread band, shrinking the gap improved its forecast relative to retaining the preceding session’s gap.",
  "The extra gain over closing it completely was clearest in the wide band (%s, 95%% interval %s).",
  "For whole-contract IV, all three band intervals against persistence crossed zero."),
  f(wide_local$mean_gain, 6), iv_interval(wide_local))
bound_note <- sprintf(paste(
  "For the %s original test pairs, this ceiling is %s points, or %s%% of persistence MAE (%s)."),
  count(test$main_pairs), f(test$main_abs_gap_bound, 5), f(100 * test$main_abs_gap_bound / test$main_persistence_mae, 2),
  f(test$main_persistence_mae, 5))
eligibility <- read_result("eligibility_summary")
recovered <- eligibility[eligibility$cohort == "Recovered", ]
combined <- eligibility[eligibility$cohort == "Combined", ]
stopifnot(nrow(recovered) == 1L, nrow(combined) == 1L)
eligibility_note <- sprintf(paste(
  "The raw source supplied a next-day central IV for all %s bracketed test origins, including %s excluded by the next-day cleaning rules.",
  "Persistence MAE was %s on those recovered rows. Across all origins, persistence (%s) still edged interpolation (%s)."),
  count(combined$rows), count(recovered$rows), f(recovered$persistence_mae, 5),
  f(combined$persistence_mae, 5), f(combined$interpolation_mae, 5))
vars <- read_result("paper_variables")
stopifnot(nrow(vars) == 9L, sum(vars$role == "Response") == 1L)
dictionary <- table_html(c("Role", "Variable", "Definition", "Unit", "Development sample"),
  vars[c("role", "label", "definition", "unit", "development_summary")])
signs <- read_result("response_sign")
signs <- signs[match(c("Negative", "Zero", "Positive"), signs$category), ]
sign_note <- sprintf("Among development responses, %s were negative, %s were zero and %s were positive.",
                     count(signs$n[1]), count(signs$n[2]), count(signs$n[3]))
ridge <- read_result("ridge_standardized")
fmt_coef <- function(x) ifelse(is.na(x), "—", sprintf("%+.5f", x))
ridge_table <- table_html(c("Predictor", "Own only", "With neighbors"),
  data.frame(ridge$label, fmt_coef(ridge$own), fmt_coef(ridge$neighbors)), 2:3)
slope <- ridge[ridge$variable == "neighbor_slope", ]
ridge_extra <- sprintf("A one-standard-deviation increase in the neighboring-strike slope shifted the fitted change by %s points, the largest absolute standardized coefficient in the augmented fit.", f(slope$neighbors, 5))
benchmark_values <- sprintf("persistence %s, interpolation %s", f(mae("Persistence", "Benchmark"), 5),
                            f(mae("Interpolation", "Benchmark"), 5))
abstract_result <- sprintf("Carrying forward today’s IV yielded the lowest mean daily absolute error (%s volatility percentage points). The own-contract forest led the fitted models (%s).",
                           f(mae("Persistence","Benchmark"), 5), f(mae("Random forest", "Own"), 5))
paired_fits <- read_result("paper_fit_contrasts")
pair <- paired_fits[paired_fits$reference == "Ridge + neighbors" & paired_fits$candidate == "Random forest, own", ]
stopifnot(nrow(pair) == 1L)
fit_contrast_note <- sprintf("The forest’s gain over the validation-leading ridge with neighbors was %s points (95%% interval %s). This descriptive interval treats both fits as fixed and does not account for selecting the test leader.",
                             f(pair$gain, 5), iv_interval(pair, 5))
gam <- read_result("gam_smooth_summary")
gn <- gam[gam$variable %in% c("interp_gap", "neighbor_slope", "bracket_width"), ]
stopifnot(nrow(gam) == 7L, nrow(gn) == 3L)
smooth_table <- table_html(c("Smooth term", "Effect at 5th pct.", "Effect at 95th pct.", "EDF"),
  data.frame(gn$label, fmt_coef(gn$effect_p05), fmt_coef(gn$effect_p95), f(gn$edf, 2)), 2:4)
gam_caption <- "Each curve spans the development 2nd–98th percentiles. Axes differ by panel. Shading gives approximate pointwise 95% intervals from the model covariance; shared date shocks are outside these bands."
own_iv <- gam[gam$variable == "iv_pp", ]
gc <- gam[gam$variable == "interp_gap", ]
gam_note <- sprintf(paste("At the 5th and 95th percentiles of current IV (%s and %s), the smooth contributed %s and %s IV points to the predicted change.",
  "For the interpolation correction, the corresponding fitted contributions were %s and %s."),
  f(own_iv$predictor_p05, 2), f(own_iv$predictor_p95, 2), sprintf("%+.3f", own_iv$effect_p05),
  sprintf("%+.3f", own_iv$effect_p95), sprintf("%+.3f", gc$effect_p05), sprintf("%+.3f", gc$effect_p95))
forest <- read_result("forest_importance")
top_own <- forest[which.max(forest$own), ]
top_neigh <- forest[which.max(forest$neighbors), ]
forest_caption <- "For each tree, one predictor was shuffled among its out-of-bag development rows. Increases in mean squared error (squared IV points) measure reliance within development dates. Table 3 measures forward test MAE."
forest_note <- sprintf(paste("The largest increase in out-of-bag MSE came from permuting %s in the own-only forest (%s) and %s in the augmented forest (%s).",
                             "Permuting the interpolation correction increased augmented-model MSE by only %s."),
                       tolower(top_own$label), f(top_own$own, 4), tolower(top_neigh$label), f(top_neigh$neighbors, 4),
                       f(forest$neighbors[forest$variable == "interp_gap"], 5))
keys <- unique(regmatches(html, gregexpr("\u007b\u007b[a-z_]+\u007d\u007d", html, perl = TRUE))[[1]])
for (marker in keys) {
  name <- substr(marker, 3L, nchar(marker) - 2L)
  html <- gsub(marker, get(name, inherits = FALSE), html, fixed = TRUE)
}
stopifnot(!grepl("{{", html, fixed = TRUE),
          all(file.exists(file.path("figures", c("daily_neighbor_gain.png", "ridge_validation.png",
                          "forest_importance.png", "gam_partial_effects.png", "spread_shrinkage_gain.png")))))
dir.create("build", showWarnings = FALSE)
writeLines(enc2utf8(html), "build/report.html", useBytes = TRUE)
candidates <- c(Sys.getenv("CHROME_BIN"), "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
                unname(Sys.which(c("google-chrome","chromium-headless-shell","chromium","chromium-browser","chrome"))))
available <- candidates[nzchar(candidates) & file.exists(candidates)]
if (!length(available)) stop("Set CHROME_BIN to a Chrome/Chromium executable to render the PDF.")
out <- file.path(normalizePath("report"), "SPXW_Report.pdf")
staging <- paste0(tempfile("spxw-report-", tmpdir = dirname(out)), ".pdf")
profile <- tempfile("spxw-chrome-")
url <- paste0("file://", utils::URLencode(normalizePath("build/report.html")))
args <- c("--headless", "--use-mock-keychain", "--password-store=basic", "--disable-gpu", "--disable-background-networking", "--no-first-run",
          "--no-pdf-header-footer", paste0("--user-data-dir=",profile), paste0("--print-to-pdf=", staging), url)
# An Intel build of R under Rosetta otherwise launches an Intel Chrome.
browser <- available[1]
if (Sys.info()[["sysname"]] == "Darwin" &&
    identical(system2("/usr/sbin/sysctl", c("-in", "hw.optional.arm64"), stdout = TRUE), "1")) {
  args <- c("-arm64", browser, args)
  browser <- "/usr/bin/arch"
}
status <- system2(browser, shQuote(args), stdout = TRUE, stderr = TRUE, timeout = 90)
if (!is.null(attr(status, "status")) || !file.exists(staging) || file.size(staging) < 10000) {
  stop("PDF creation failed: ", paste(status, collapse = "\n"))
}
if (!file.rename(staging, out)) stop("Could not save report PDF.")
unlink(profile, recursive = TRUE)
