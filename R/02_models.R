# Run from the project root after building build/panel.rds.
suppressPackageStartupMessages(library(mgcv))
if (!requireNamespace("ranger", quietly = TRUE)) {
  stop("Install the ranger package to fit the random forests.")
}

panel <- readRDS("build/panel.rds")
own <- c("iv_pp", "is_put", "log_moneyness", "T", "rel_spread")
augmented <- c(own, "interp_gap", "neighbor_slope", "bracket_width")
feature_sets <- list(Own = own, Neighbors = augmented)
stopifnot(all(vapply(panel[c(augmented, "delta_iv")], function(x) all(is.finite(x)), logical(1))))
panel <- panel[order(panel$target_date, panel$contract), ]
train <- panel[panel$target_date < as.Date("2022-11-01"), ]
fold_edges <- as.Date(c("2022-08-01", "2022-09-01", "2022-10-01", "2022-11-01"))
grid <- list(Ridge = c(0.001, 0.1, 1, 10, 100), GAM = c(5, 9), "Random forest" = c(6, 12))
param_names <- c(Ridge = "lambda", GAM = "basis dimension", "Random forest" = "maximum depth")
fit_seed <- 4052L

# One value per held-out target date. All methods use the exact same rows.
daily <- function(d, prediction) {
  stopifnot(length(prediction) == nrow(d), all(is.finite(prediction)))
  day <- factor(d$target_date)
  data.frame(date = as.Date(levels(day)), mae = as.numeric(tapply(abs(d$delta_iv - prediction), day, mean)),
             n = as.integer(table(day)))
}

fit_model <- function(method, d, variables, value, seed, explain_forest = FALSE) {
  if (method == "Ridge") {
    x <- scale(as.matrix(d[variables]))
    y_mean <- mean(d$delta_iv)
    # Penalized SSE / n + lambda * sum(beta^2); unpenalized intercept.
    coefficient <- solve(crossprod(x) / nrow(x) + diag(value, ncol(x)),
                         crossprod(x, d$delta_iv - y_mean) / nrow(x))
    return(list(center = attr(x, "scaled:center"), scale = attr(x, "scaled:scale"),
                intercept = y_mean, coefficient = coefficient))
  }
  if (method == "GAM") {
    continuous <- setdiff(variables, "is_put")
    terms <- sprintf("s(%s, bs='cr', k=%d)", continuous, as.integer(value))
    formula <- reformulate(c("is_put", terms), response = "delta_iv")
    return(bam(formula, data = d, discrete = TRUE, method = "fREML", nthreads = 1L))
  }
  ranger::ranger(x = d[variables], y = d$delta_iv, num.trees = 100L,
                 mtry = floor(sqrt(length(variables))), min.node.size = 20L,
                 max.depth = as.integer(value), replace = FALSE, sample.fraction = 0.2,
                 seed = seed, oob.error = explain_forest,
                 importance = if (explain_forest) "permutation" else "none",
                 scale.permutation.importance = FALSE, num.threads = 2L)
}

predict_model <- function(method, model, d, variables) {
  if (method == "Ridge") {
    x <- scale(as.matrix(d[variables]), center = model$center, scale = model$scale)
    return(drop(model$intercept + x %*% model$coefficient))
  }
  if (method == "GAM") return(as.numeric(predict(model, newdata = d, type = "response")))
  as.numeric(predict(model, data = d[variables], num.threads = 2L)$predictions)
}

baseline <- function(method, d) {
  if (method == "Persistence") return(rep(0, nrow(d)))
  d$interp_gap
}

summarize_fold <- function(scores, fold, method, features, parameter, value) {
  data.frame(fold = fold, method = method, features = features, parameter = parameter, value = value,
             mae = mean(scores$mae), n_dates = nrow(scores), n = sum(scores$n))
}

validation_rows <- list()
for (fold in seq_len(length(fold_edges) - 1L)) {
  fit_data <- train[train$target_date < fold_edges[fold], ]
  val_data <- train[train$target_date >= fold_edges[fold] & train$target_date < fold_edges[fold + 1L], ]
  fold_name <- format(fold_edges[fold], "%Y-%m")
  stopifnot(max(fit_data$target_date) < min(val_data$target_date))
  for (method in c("Persistence", "Interpolation")) {
    scores <- daily(val_data, baseline(method, val_data))
    validation_rows[[length(validation_rows) + 1L]] <- summarize_fold(
      scores, fold_name, method, "Benchmark", "fixed", NA_real_)
  }
  for (method in names(grid)) {
    for (features in names(feature_sets)) {
      variables <- feature_sets[[features]]
      for (value in grid[[method]]) {
        message("Validation ", fold_name, " | ", method, " | ", features, " | ", value)
        model <- fit_model(method, fit_data, variables, value, fit_seed + fold)
        scores <- daily(val_data, predict_model(method, model, val_data, variables))
        validation_rows[[length(validation_rows) + 1L]] <- summarize_fold(
          scores, fold_name, method, features, param_names[[method]], value)
      }
    }
  }
}
validation <- do.call(rbind, validation_rows)
write.csv(validation, "results/validation.csv", row.names = FALSE)

# Pool validation *dates*, not contract-days or equally weighted months.
choices <- list()
for (method in names(grid)) {
  for (features in names(feature_sets)) {
    rows <- validation[validation$method == method & validation$features == features, ]
    losses <- vapply(grid[[method]], function(v) {
      cell <- rows[rows$value == v, ]
      weighted.mean(cell$mae, cell$n_dates)
    }, numeric(1))
    best <- which.min(losses) # ties retain the earlier predeclared candidate
    choices[[length(choices) + 1L]] <- data.frame(method = method, features = features,
          parameter = param_names[[method]], value = grid[[method]][best], mae = losses[best])
  }
}
choices <- do.call(rbind, choices)
write.csv(choices, "results/tuning_choices.csv", row.names = FALSE)
rm(fit_data, val_data, model)

# Fixed holdout: tune above, refit on all development dates, then score each variant once.
test <- panel[panel$target_date >= as.Date("2022-11-01"), ]
stopifnot(nrow(train) == 175771L, nrow(test) == 84362L)
scores_list <- list()
coefficient_list <- list()
final_predictions <- test[c("target_date", "contract", "rel_spread", "delta_iv")]
for (method in c("Persistence", "Interpolation")) {
  scores_list[[method]] <- transform(daily(test, baseline(method, test)), method = method, features = "Benchmark")
}
for (i in seq_len(nrow(choices))) {
  choice <- choices[i, ]
  method <- choice$method
  features <- choice$features
  variables <- feature_sets[[features]]
  message("Final fit | ", method, " | ", features, " | ", choice$value)
  model <- fit_model(method, train, variables, choice$value, fit_seed,
                     explain_forest = method == "Random forest")
  if (method == "GAM" || method == "Random forest") {
    tag <- if (method == "GAM") "gam" else "forest"
    saveRDS(model, file.path("build", paste0(tag, "_", tolower(features), ".rds")))
  }
  pred <- predict_model(method, model, test, variables)
  final_predictions[[paste(method, features, sep = ":")]] <- pred
  scores_list[[paste(method, features)]] <- transform(daily(test, pred), method = method, features = features)
  if (method == "Ridge") {
    coefficient_list[[features]] <- data.frame(features = features, variable = variables,
             training_mean = model$center, training_sd = model$scale,
             coefficient_per_sd = drop(model$coefficient), intercept = model$intercept)
  }
}
scores <- do.call(rbind, scores_list)
saveRDS(final_predictions, "build/final_predictions.rds", compress = FALSE)
stopifnot(all(table(scores$date) == 8L), length(unique(scores$date)) == 42L)
write.csv(scores[c("date", "method", "features", "mae", "n")], "results/daily_scores.csv", row.names = FALSE)
write.csv(do.call(rbind, coefficient_list), "results/ridge_coefficients.csv", row.names = FALSE)
