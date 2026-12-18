library(dplyr)
library(ggplot2)
library(sf)
library(mlr)
library(ranger)
library(blockCV)

settings <- list(
  data_path = "01_data/02_processed_files/PArand_complete_final.rds",
  block_size_m = 1000,
  folds = 5L,
  search_iterations = 50L,
  num_trees = 1000L,
  num_threads = 1L,
  permutation_repeats = 10L,
  seed = 1234L,
  winter_sav_zero = FALSE,
  make_pdp = TRUE,
  make_maps = FALSE,
  grid_path = "01_data/02_processed_files/grid50m_depthsavfetchzone.xls",
  shoreline_path = "01_data/04_shapefiles/HH_Poly_Mar2025/HH_WaterLinesToPoly_21Mar2025.shp"
)

predictor_names <- c(
  "depth_m", "SAV", "season", "zone", "fetch", "shoreline_distance_m"
)
predictor_labels <- c(
  depth_m = "Depth (m)", SAV = "SAV (%)", season = "Season",
  zone = "Zone", fetch = "Fetch",
  shoreline_distance_m = "Distance to shoreline (m)"
)

make_spatial_instance <- function(task, fold_ids) {
  fold_levels <- sort(unique(fold_ids))
  stopifnot(
    length(fold_ids) == mlr::getTaskSize(task),
    !anyNA(fold_ids), length(fold_levels) >= 2L
  )
  target <- mlr::getTaskTargets(task)
  for (fold in fold_levels) {
    if (length(unique(target[fold_ids == fold])) != 2L ||
        length(unique(target[fold_ids != fold])) != 2L) {
      stop("Every training and validation fold must contain both classes.")
    }
  }
  instance <- mlr::makeResampleInstance(
    mlr::makeResampleDesc("CV", iters = length(fold_levels)), task = task
  )
  instance$train.inds <- lapply(fold_levels, function(fold) which(fold_ids != fold))
  instance$test.inds <- lapply(fold_levels, function(fold) which(fold_ids == fold))
  stopifnot(identical(sort(unlist(instance$test.inds)), seq_along(fold_ids)))
  instance
}

choose_threshold <- function(prediction) {
  probabilities <- prediction$data$prob.pres
  observed <- prediction$data$truth == "pres"
  counts <- data.frame(probability = probabilities, observed = observed) |>
    summarise(pres = sum(observed), abs = sum(!observed), .by = probability) |>
    arrange(desc(probability)) |>
    mutate(
      sensitivity = cumsum(pres) / sum(pres),
      specificity = 1 - cumsum(abs) / sum(abs),
      tss = sensitivity + specificity - 1
    )
  counts$probability[which.max(counts$tss)]
}

score_predictions <- function(prediction, threshold) {
  observed <- prediction$data$truth == "pres"
  probability <- prediction$data$prob.pres
  predicted <- probability >= threshold
  sensitivity <- sum(predicted & observed) / sum(observed)
  specificity <- sum(!predicted & !observed) / sum(!observed)
  data.frame(
    auc = unname(mlr::performance(prediction, measures = mlr::auc)),
    brier = mean((as.numeric(observed) - probability)^2),
    sensitivity = sensitivity, specificity = specificity,
    tss = sensitivity + specificity - 1, threshold = threshold
  )
}

permutation_importance <- function(model, validation, repeats, seed) {
  set.seed(seed)
  observed <- as.numeric(validation$presence == "pres")
  loss <- function(newdata) {
    probability <- predict(model, data = newdata)$predictions[, "pres"]
    mean((observed - probability)^2)
  }
  baseline <- loss(validation)
  bind_rows(lapply(setdiff(names(validation), "presence"), function(feature) {
    increases <- replicate(repeats, {
      shuffled <- validation
      shuffled[[feature]] <- sample(shuffled[[feature]])
      loss(shuffled) - baseline
    })
    data.frame(feature = feature, repeat_id = seq_len(repeats), increase = increases)
  }))
}

raw_data <- readRDS(settings$data_path) |>
  sf::st_drop_geometry()
required_columns <- c("presence", predictor_names, "rand_long", "rand_lat")
missing_columns <- setdiff(required_columns, names(raw_data))
if (length(missing_columns) > 0L) {
  stop("Missing input columns: ", paste(missing_columns, collapse = ", "))
}
if (!all(as.character(raw_data$presence) %in% c("0", "1"))) {
  stop("Input presence must contain only 0 and 1, with no missing values.")
}

pa_data <- raw_data |>
  dplyr::select(all_of(required_columns)) |>
  mutate(
    row_id = row_number(),
    presence = factor(as.character(presence), levels = c("0", "1"), labels = c("abs", "pres")),
    season = factor(season), zone = factor(zone)
  )
if (settings$winter_sav_zero) {
  pa_data <- pa_data |> mutate(SAV = if_else(season == "Winter", 0, SAV))
}
if (anyNA(pa_data)) {
  stop("Missing data found. Resolve missing predictors/coordinates before fitting.")
}
numeric_columns <- c("depth_m", "SAV", "fetch", "shoreline_distance_m", "rand_long", "rand_lat")
if (!all(vapply(pa_data[numeric_columns], is.numeric, logical(1))) ||
    !all(vapply(pa_data[numeric_columns], function(values) all(is.finite(values)), logical(1)))) {
  stop("Continuous predictors and coordinates must be finite numeric values.")
}
stopifnot(all(abs(pa_data$rand_long) <= 180), all(abs(pa_data$rand_lat) <= 90))

pts_sf <- st_as_sf(pa_data, coords = c("rand_long", "rand_lat"), crs = 4326) |>
  st_transform(32617)
model_data <- pa_data |> dplyr::select(presence, all_of(predictor_names)) |> as.data.frame()

set.seed(settings$seed)
spatial_blocks <- blockCV::cv_spatial(
  x = pts_sf, column = "presence", size = settings$block_size_m,
  k = settings$folds, selection = "random", iteration = 50,
  progress = FALSE, plot = FALSE
)
fold_ids <- spatial_blocks$folds_ids
stopifnot(!anyNA(fold_ids), length(unique(fold_ids)) == settings$folds)
fold_balance <- pa_data |>
  mutate(fold = fold_ids) |>
  count(fold, presence, .drop = FALSE)

base_learner <- mlr::makeLearner(
  "classif.ranger", predict.type = "prob", num.trees = settings$num_trees,
  num.threads = settings$num_threads, respect.unordered.factors = "order"
)
parameter_space <- ParamHelpers::makeParamSet(
  ParamHelpers::makeIntegerParam("mtry", lower = 1, upper = length(predictor_names)),
  ParamHelpers::makeNumericParam("sample.fraction", lower = 0.2, upper = 0.9),
  ParamHelpers::makeIntegerParam("min.node.size", lower = 1, upper = 10)
)
tuning_control <- mlr::makeTuneControlRandom(maxit = settings$search_iterations)
full_task <- mlr::makeClassifTask(data = model_data, target = "presence", positive = "pres")
set.seed(settings$seed)
full_instance <- make_spatial_instance(full_task, fold_ids)

nested_results <- lapply(sort(unique(fold_ids)), function(outer_fold) {
  training_rows <- which(fold_ids != outer_fold)
  validation_rows <- which(fold_ids == outer_fold)
  training_data <- model_data[training_rows, , drop = FALSE]
  validation_data <- model_data[validation_rows, , drop = FALSE]
  training_task <- mlr::makeClassifTask(
    data = training_data, target = "presence", positive = "pres"
  )
  set.seed(settings$seed + outer_fold)
  inner_instance <- make_spatial_instance(training_task, fold_ids[training_rows])
  tuning <- mlr::tuneParams(
    learner = base_learner, task = training_task, resampling = inner_instance,
    par.set = parameter_space, control = tuning_control, measures = mlr::auc,
    show.info = FALSE
  )
  tuned_learner <- mlr::setHyperPars(base_learner, par.vals = tuning$x)
  set.seed(settings$seed + 100L + outer_fold)
  inner_predictions <- mlr::resample(
    tuned_learner, training_task, resampling = inner_instance,
    measures = mlr::auc, show.info = FALSE
  )
  threshold <- choose_threshold(inner_predictions$pred)
  set.seed(settings$seed + 200L + outer_fold)
  fitted_model <- mlr::train(tuned_learner, training_task)
  validation_prediction <- predict(fitted_model, newdata = validation_data)
  list(
    fold = outer_fold,
    parameters = tuning$x,
    metrics = score_predictions(validation_prediction, threshold) |>
      mutate(fold = outer_fold, n = length(validation_rows)),
    predictions = data.frame(
      row_id = pa_data$row_id[validation_rows], fold = outer_fold,
      observed = as.numeric(validation_data$presence == "pres"),
      probability = validation_prediction$data$prob.pres,
      threshold = threshold
    ),
    importance = permutation_importance(
      mlr::getLearnerModel(fitted_model), validation_data,
      settings$permutation_repeats, settings$seed + 300L + outer_fold
    ) |> mutate(fold = outer_fold)
  )
})

fold_metrics <- bind_rows(lapply(nested_results, function(result) result$metrics))
metric_summary <- fold_metrics |>
  summarise(across(c(auc, brier, sensitivity, specificity, tss), list(mean = mean, sd = sd)))
oof_predictions <- bind_rows(lapply(nested_results, function(result) result$predictions)) |>
  arrange(row_id) |>
  mutate(residual = observed - probability, predicted = probability >= threshold)
stopifnot(identical(oof_predictions$row_id, pa_data$row_id))
confusion_matrix <- with(oof_predictions, table(
  observed = factor(observed, levels = c(0, 1), labels = c("abs", "pres")),
  predicted = factor(predicted, levels = c(FALSE, TRUE), labels = c("abs", "pres"))
))

calibration_data <- oof_predictions |>
  mutate(bin = cut(probability, breaks = seq(0, 1, 0.1), include.lowest = TRUE)) |>
  summarise(mean_prediction = mean(probability), observed_rate = mean(observed), n = n(), .by = bin)
calibration_plot <- ggplot(calibration_data, aes(mean_prediction, observed_rate)) +
  geom_abline(slope = 1, intercept = 0, linetype = 2) +
  geom_point(aes(size = n)) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(x = "Spatial held-out prediction", y = "Observed presence frequency")

importance_by_fold <- bind_rows(lapply(nested_results, function(result) result$importance)) |>
  summarise(increase_brier = mean(increase), .by = c(fold, feature))
importance_summary <- importance_by_fold |>
  summarise(mean_increase = mean(increase_brier), sd_across_folds = sd(increase_brier), .by = feature) |>
  mutate(label = unname(predictor_labels[feature])) |>
  arrange(desc(mean_increase))
importance_plot <- ggplot(importance_summary, aes(mean_increase, reorder(label, mean_increase))) +
  geom_vline(xintercept = 0, linetype = 2) +
  geom_col(fill = "steelblue") +
  labs(x = "Mean increase in held-out Brier score after permutation", y = NULL)

residual_points <- pts_sf
residual_points$residual <- oof_predictions$residual
residual_map <- ggplot(residual_points) +
  geom_sf(aes(colour = residual), size = 0.7) +
  scale_colour_gradient2(low = "blue", mid = "grey90", high = "red") +
  labs(colour = "Observed - predicted")
zone_residuals <- pa_data |>
  mutate(residual = oof_predictions$residual) |>
  summarise(mean_residual = mean(residual), n = n(), .by = zone)
residual_locations <- residual_points |>
  st_drop_geometry() |>
  mutate(easting = st_coordinates(residual_points)[, 1], northing = st_coordinates(residual_points)[, 2]) |>
  summarise(residual = mean(residual), n = n(), .by = c(easting, northing))
moran_result <- NULL
if (nrow(residual_locations) >= 3L) {
  neighbours <- spdep::dnearneigh(
    as.matrix(residual_locations[c("easting", "northing")]),
    d1 = 0, d2 = settings$block_size_m
  )
  if (sum(spdep::card(neighbours)) > 0L) {
    weights <- spdep::nb2listw(neighbours, style = "W", zero.policy = TRUE)
    set.seed(settings$seed)
    moran_result <- spdep::moran.mc(
      residual_locations$residual, weights, nsim = 999, zero.policy = TRUE
    )
  }
}

set.seed(settings$seed)
final_tuning <- mlr::tuneParams(
  learner = base_learner, task = full_task, resampling = full_instance,
  par.set = parameter_space, control = tuning_control, measures = mlr::auc,
  show.info = FALSE
)
final_learner <- mlr::setHyperPars(base_learner, par.vals = final_tuning$x)
set.seed(settings$seed)
final_model <- mlr::train(final_learner, full_task)
final_rf <- mlr::getLearnerModel(final_model)

pdp_results <- NULL
pdp_plots <- NULL
if (settings$make_pdp) {
  pdp_results <- setNames(lapply(predictor_names, function(feature) {
    pdp::partial(
      final_rf, pred.var = feature, prob = TRUE, which.class = 2,
      train = as.data.frame(model_data[predictor_names]),
      grid.resolution = 30, progress = "none"
    )
  }), predictor_names)
  pdp_plots <- lapply(predictor_names, function(feature) {
    pdp_data <- pdp_results[[feature]]
    pdp_plot <- ggplot(pdp_data, aes(.data[[feature]], yhat)) +
      labs(x = predictor_labels[[feature]], y = "Partial dependence (model score)")
    if (is.numeric(pdp_data[[feature]])) {
      pdp_plot + geom_line()
    } else {
      pdp_plot + geom_col() + theme(axis.text.x = element_text(angle = 35, hjust = 1))
    }
  })
  names(pdp_plots) <- predictor_names
}

settings$make_maps<-TRUE

surface <- NULL
suitability_map <- NULL
if (settings$make_maps) {
  surface <- readxl::read_excel(settings$grid_path)
  if ("sav" %in% names(surface) && !"SAV" %in% names(surface)) {
    surface <- surface |> dplyr::rename(SAV = sav)
  }
  grid_columns <- c(setdiff(predictor_names, "season"), "longitude", "latitude")
  if (!all(grid_columns %in% names(surface))) {
    stop("Prediction grid is missing: ", paste(setdiff(grid_columns, names(surface)), collapse = ", "))
  }
  surface <- surface |>
    mutate(zone = factor(trimws(as.character(zone)), levels = levels(model_data$zone))) |>
    tidyr::crossing(season = levels(model_data$season)) |>
    mutate(season = factor(season, levels = levels(model_data$season)))
  if (settings$winter_sav_zero) {
    surface <- surface |> mutate(SAV = if_else(season == "Winter", 0, SAV))
  }
  if (anyNA(surface[c(predictor_names, "longitude", "latitude")])) {
    stop("Prediction grid has missing values or zone labels not present in the training data.")
  }
  surface$score <- predict(final_rf, data = as.data.frame(surface[predictor_names]))$predictions[, "pres"]
  continuous_predictors <- c("depth_m", "SAV", "fetch", "shoreline_distance_m")
  surface$within_training_range <- Reduce(`&`, lapply(continuous_predictors, function(feature) {
    surface[[feature]] >= min(model_data[[feature]]) & surface[[feature]] <= max(model_data[[feature]])
  }))
  surface$score_masked <- ifelse(surface$within_training_range, surface$score, NA_real_)
  surface_xy <- surface |>
    st_as_sf(coords = c("longitude", "latitude"), crs = 4326) |>
    st_transform(32617) |>
    st_coordinates()
  surface$easting <- surface_xy[, 1]
  surface$northing <- surface_xy[, 2]
  shore <- st_read(settings$shoreline_path, quiet = TRUE) |> st_transform(32617)
  suitability_map <- ggplot() +
    geom_tile(data = surface, aes(easting, northing, fill = score_masked), width = 50, height = 50) +
    geom_sf(data = shore, fill = NA, colour = "grey40") +
    scale_fill_viridis_c(name = "Relative suitability", limits = c(0, 1), na.value = "grey90") +
    facet_wrap(~season) + coord_sf(crs = 32617) + labs(x = "Easting (m)", y = "Northing (m)")
}

spatial_rf_results <- list(
  settings = settings, fold_balance = fold_balance,
  spatial_blocks = spatial_blocks, fold_assignments = data.frame(row_id = pa_data$row_id, fold = fold_ids),
  fold_metrics = fold_metrics, metric_summary = metric_summary,
  confusion_matrix = confusion_matrix, oof_predictions = oof_predictions,
  nested_parameters = lapply(nested_results, function(result) result$parameters),
  importance_by_fold = importance_by_fold, importance_summary = importance_summary,
  calibration_data = calibration_data, zone_residuals = zone_residuals,
  moran_result = moran_result, final_tuning = final_tuning,
  final_model = final_model, final_rf = final_rf, pdp_results = pdp_results,
  surface = surface,
  plots = list(calibration = calibration_plot, importance = importance_plot,
               residuals = residual_map, pdp = pdp_plots, suitability = suitability_map)
)

spatial_rf_results$metric_summary