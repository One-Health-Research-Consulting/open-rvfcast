#' Fit the final model on a given outer fold of the fitting data
#'
#'
#' @title fit_model

#' @param final_hyper_set The choice of hyperparameters for final model fitting
#' @param full_data Full training set and test data
#' @param train_data Training data (splitted_data_fitting$train_data[[1]])
#' @param test_data Test data (splitted_data_fitting$test_data[[1]])
#' @param threshold For assigning a 1 | estimated prob
#' @param weightings weight assigned to 1s in binomial loss metric
#' @param start_p initilization point for base intercept
#' @param id_cols Columns that define a unique data point
#' @param out_dir Where to save output
#' @param overwrite Boolean to recalculate and save over a previously saved file or not
#' @param DEBUG If TRUE reduce to a small dataset for code testing
#' @param index_boost Multiplier applied on top of the class-imbalance weight for
#'   country-level index cases, i.e. an index case counts as (1 + index_boost) times an
#'   ordinary positive case in reporting metrics.
#' @param interaction_constraints Output of define_interaction_constraints() (the
#'   interaction_constraints target), or NULL for none
#' @return Tibble of model fit output
#' @author Morgan Kain
#' @export

fit_model <- function(final_hyper_set, full_data, train_data, test_data, threshold, weightings, start_p, id_cols, out_dir, overwrite, DEBUG, index_boost = 1, interaction_constraints = NULL) {

  ## load the csv of the finalized hyperparameter set. The probability calibration
   ## coefficients (calib_*) are columns on this same file -- see
   ## write_calibrated_hyperparameters -- rather than a separately-supplied path
  final_hyper_set <- read.csv(final_hyper_set)
  calibration     <- read_calibration_coefficients(final_hyper_set)

  ## Tag file names with the constraints and calibration so a changed model never reuses
   ## saved fits from an older one (the tag goes last so downstream prefix matching still works)
  ## The block's training rows are part of the tag too, so a change in which rows it trains on
   ## (e.g. fold_data(close_outcome_windows = TRUE), or new data in forecast mode) forces a refit
  fit_tag <- substr(digest::digest(list(interaction_constraints$tag, calibration, full_data$train_data[[1]])), 1, 8)

  ## Set filenames
  save_filename <- paste(
      out_dir
    , "/"
    , "model_fit_"
    , full_data$outer_fold_id
    , "_for_"
    , full_data$type[1]
    , "_tune_grid_"
    , final_hyper_set$tuning_grid_id
    , "_tune_index_"
    , final_hyper_set$index
    , "_"
    , fit_tag
    , ".Rds"
    , sep = "")

  ## partial filenames as well for partial dependence plots so the entire workflow doesn't need to be loaded
  save_filename2 <- paste(
      out_dir
    , "/"
    , "parsnip_fit_"
    , full_data$outer_fold_id
    , "_for_"
    , full_data$type[1]
    , "_tune_grid_"
    , final_hyper_set$tuning_grid_id
    , "_tune_index_"
    , final_hyper_set$index
    , "_"
    , fit_tag
    , ".Rds"
    , sep = "")

  save_filename3 <- paste(
      out_dir
    , "/"
    , "recipe_"
    , full_data$outer_fold_id
    , "_for_"
    , full_data$type[1]
    , "_tune_grid_"
    , final_hyper_set$tuning_grid_id
    , "_tune_index_"
    , final_hyper_set$index
    , "_"
    , fit_tag
    , ".Rds"
    , sep = "")

  ## Loading these Rds are very slow, so just checking that they exist
  if (file.exists(save_filename) && !overwrite) {
    message("file already exists and can be loaded, skipping processing")
    return(c(save_filename, save_filename2, save_filename3))
  }

  ## Extract the needed data
  ## 1) full amount of training data (all the stuff from the hyperparameter tuning step)
  ## 2) some portion of the data from the left-out period depending on what forecast window is being predicted
  ## country_index_outbreak is dropped from training data here (never a predictor -- by
   ## construction it's 1 only where outbreak is also 1, so leaving it in would be leakage),
   ## the same treatment already given to cases
  outer_tbl_train <- rbind(
    train_data |>
      dplyr::filter(index %in% full_data$train_data[[1]]) |>
      dplyr::select(-c(cases, country_index_outbreak)) |>
      mutate(outbreak = factor(outbreak, levels = c(1, 0)))
  , test_data |>
      dplyr::filter(index %in% full_data$train_data[[1]]) |>
      dplyr::select(-c(cases, country_index_outbreak)) |>
      mutate(outbreak = factor(outbreak, levels = c(1, 0)))
  ) |>
    mutate(forecast_interval = as.factor(forecast_interval))

  ## Class imbalance is handled via scale_pos_weight in the engine rather than
   ## case weights in the workflow, which corrupts min_child_weight semantics
  spw <- calc_spw(outer_tbl_train)

  ## country_index_outbreak is kept here (unlike outer_tbl_train above) -- it's a native
   ## column on test_data (see get_rvf_response/lag_join_aggregate), used below to weight
   ## reporting metrics toward the cases a real warning system most needs to catch
  outer_tbl_assess  <- test_data |>
    dplyr::filter(index %in% full_data$assess_data[[1]]) |>
    dplyr::select(-c(cases)) |>
    mutate(outbreak = factor(outbreak, levels = c(1, 0))) |>
    mutate(forecast_interval = as.factor(forecast_interval)) |>
    mutate(
      weights = length(which(outbreak == "0")) / max(length(which(outbreak == "1")), 1)
    , weights = ifelse(outbreak == "0", 1, weights)
      ## Extra emphasis for country-level index cases on top of the class-imbalance
       ## weight above; training itself is untouched by this
    , weights = weights * (1 + index_boost * country_index_outbreak)
    , .after = "index"
    )

  if (DEBUG) {
    outer_tbl_train  <- outer_tbl_train[sample(seq_len(nrow(outer_tbl_train)), 100000), ]
  }

  ## Attempt to clear up some ram
  rm(train_data, test_data)
  gc()
  
  ## Set up and fit the final model for this outer fold
  rec       <- make_recipe(outer_tbl_train, id_cols = id_cols)
  model_fit <- fit_constrained_workflow(
    rec                     = rec
  , training                = outer_tbl_train
  , params                  = final_hyper_set
  , start_p                 = start_p
  , spw                     = spw
  , interaction_constraints = interaction_constraints)

  ## Predict probabilities on outer assessment
  preds <- predict(model_fit, outer_tbl_assess, type = "prob") |>
    bind_cols(
        outer_tbl_assess |>
        select(outbreak)
    ) |>
    mutate(outbreak = factor(outbreak, levels = c("1", "0")))

  ## Keep the uncalibrated prediction and the scale_pos_weight used, so calibration can be
   ## re-checked later. Names start with "." so they never collide with test_data columns
   ## in downstream joins (see examine_fits_within)
  spw_used <- spw * resolve_spw_multiplier(final_hyper_set)
  preds    <- preds |> mutate(.pred_1_raw = .pred_1, .spw_used = spw_used)

  ## Apply the probability calibration (one intercept per forecast window, shared slope)
  if (!is.null(calibration)) {
    preds <- preds |>
      mutate(
        .pred_1 = apply_probability_calibration(.pred_1_raw, spw_used, outer_tbl_assess$forecast_interval, calibration)
      , .pred_0 = 1 - .pred_1
      )
  } else {
    warning("No calib_* columns in the hyperparameter set, so predictions are uncalibrated",
            if (!is.null(final_hyper_set$k)) " (a legacy k column was found and ignored)", ".")
  }

  ## Compare distributions of predicted probabilities for 1s vs 0s
  preds_hist <- ggplot(preds, aes(x = .pred_1)) + 
    geom_density(aes(fill = outbreak), colour = NA, alpha = 0.3) +
    scale_fill_brewer(palette = "Dark2")
    
  ## Extract predicted probability for class 1 from already-computed preds
  prob1     <- preds$.pred_1
  truth     <- factor(outer_tbl_assess[["outbreak"]], levels = c("1", "0"))
  class_hat <- apply(
      threshold |> matrix()
    , 1
    , FUN = function(x) factor(ifelse(prob1 >= x, "1", "0"), levels = c("1", "0"))
  )

  ## Compute metrics
  metrics <- compute_metrics_vec(
      truth       = truth
    , threshold   = threshold
    , weightings  = weightings
    , caseweights = outer_tbl_assess |> pull(weights)
    , prob1       = prob1
    , class_hat   = class_hat
    , event_level = "first"
    , index_flag  = outer_tbl_assess |> pull(country_index_outbreak)
  ) |>
  mutate(
    outer_fold = full_data$outer_fold_id
  , .before    = 1
  ) |>
  bind_cols(final_hyper_set)

  ## Return
  model_out <- tibble(
    outer_fold_id = full_data$outer_fold_id
  , path          = save_filename
  , preds         = preds |> list()
  , hyperparams   = final_hyper_set |> list()
  , metrics       = metrics |> list()
  )

  saveRDS(model_out, save_filename)
  saveRDS(model_fit |> extract_fit_parsnip(), save_filename2)
  saveRDS(model_fit |> extract_recipe(estimated = TRUE), save_filename3)

  c(save_filename, save_filename2, save_filename3)

}

build_model_out_for_eval <- function(model_fits, full_data) {
  model_fits <- model_fits[grepl("/model_fit_", model_fits)]
  safe_join_names <- purrr::map(seq_along(model_fits), .f = function(i) {
    readRDS(model_fits[i])
  }) |> bind_rows()
  full_data |> left_join(safe_join_names)
}
