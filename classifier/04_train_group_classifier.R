# Train and compare 3 classifiers for all 12 group_*_s2 columns
# Models:
# - Random Forest (caret method = "rf", ntree = 300)
# - Multinomial Logistic Regression (caret method = "multinom")
# - XGBoost tree (caret method = "xgbTree")
#
# Predictors:
# - Gender, AgeCurrent, State, HiContactJob, RuralUrban_RuralUrban, LeftRight_LeftRight
# - all columns starting with TrustInstitutions_
# - all columns starting with C19Self
#
# Outputs:
# - classifier_comparison_plot.png
# - kappa_heatmap.png
# - importance_<target>.png for best model per group
# - group_classifier_all_results.rds (all models + metrics)

set.seed(20260225)  # based on current date: 2026-02-25

library(caret)
library(ggplot2)
library(nnet)
library(randomForest)
library(xgboost)
library(here)

required_pkgs <- c("caret", "ggplot2", "nnet", "randomForest", "xgboost", "here")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop(sprintf(
    "Missing required packages: %s. Install them before running.",
    paste(missing_pkgs, collapse = ", ")
  ))
}

cleaned_data_dir <- here::here("cleaned_data")
plots_dir <- here::here("classifier", "plots")
dir.create(cleaned_data_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(plots_dir, recursive = TRUE, showWarnings = FALSE)

data_path <- file.path(cleaned_data_dir, "classified.csv")
if (!file.exists(data_path)) {
  stop(sprintf("Could not find classified.csv at: %s", data_path))
}

df <- read.csv(data_path, stringsAsFactors = FALSE, check.names = FALSE)

expected_targets <- as.vector(outer(
  c("Household", "Friends", "Work", "Country"),
  c("Mask", "Distancing", "Vaccination"),
  function(scope, behavior) paste0("group_", scope, "_", behavior, "_s2")
))

target_cols <- intersect(expected_targets, names(df))
missing_targets <- setdiff(expected_targets, target_cols)
if (length(missing_targets) > 0) {
  stop(sprintf(
    "Expected 12 group_*_s2 columns but some are missing: %s",
    paste(missing_targets, collapse = ", ")
  ))
}

base_predictors <- c(
  "Gender",
  "AgeCurrent",
  "State",
  "HiContactJob",
  "RuralUrban_RuralUrban",
  "LeftRight_LeftRight"
)
trust_cols <- grep("^TrustInstitutions_", names(df), value = TRUE)
c19self_cols <- grep("^C19Self", names(df), value = TRUE)

raw_predictors <- unique(c(base_predictors, trust_cols, c19self_cols))
missing_predictors <- setdiff(raw_predictors, names(df))
if (length(missing_predictors) > 0) {
  stop(sprintf("Missing expected predictors: %s", paste(missing_predictors, collapse = ", ")))
}

model_names <- c("rf", "multinom", "xgbTree")

trust_mapping_function <- function(x) {
  x <- trimws(tolower(as.character(x)))
  out <- rep(NA_real_, length(x))
  out[x == "1 - sehr wenig vertrauen"] <- 1
  out[x == "2 - wenig vertrauen"] <- 2
  out[x == "3 - weder wenig noch viel vertrauen"] <- 3
  out[x == "4 - viel vertrauen"] <- 4
  out[x == "5 - sehr viel vertrauen"] <- 5
  suppressWarnings({
    numeric_x <- as.numeric(x)
  })
  out[is.na(out)] <- numeric_x[is.na(out)]
  out
}

c19_mapping_function <- function(x) {
  x <- trimws(tolower(as.character(x)))
  out <- rep(NA_real_, length(x))
  out[x == "stimme gar nicht zu"] <- 1
  out[x == "stimme weitgehend nicht zu"] <- 2
  out[x == "stimme eher nicht zu"] <- 3
  out[x == "stimme eher zu"] <- 4
  out[x == "stimme weitgehend zu"] <- 5
  out[x == "stimme voll und ganz zu"] <- 6
  suppressWarnings({
    numeric_x <- as.numeric(x)
  })
  out[is.na(out)] <- numeric_x[is.na(out)]
  out
}

add_trust_scores <- function(data, trust_columns) {
  trust_cols_no_gen <- setdiff(trust_columns, "TrustInstitutions_Gen")
  trust_numeric_cols <- character(0)
  
  for (col_name in trust_cols_no_gen) {
    num_col <- paste0(col_name, "_numeric")
    data[[num_col]] <- trust_mapping_function(data[[col_name]])
    trust_numeric_cols <- c(trust_numeric_cols, num_col)
  }
  
  if (length(trust_numeric_cols) > 0) {
    data$trust_score <- rowMeans(data[, trust_numeric_cols, drop = FALSE], na.rm = TRUE)
    data$trust_score[is.nan(data$trust_score)] <- NA_real_
  } else {
    data$trust_score <- NA_real_
  }
  
  if ("TrustInstitutions_Gen" %in% names(data)) {
    data$trust_gen <- trust_mapping_function(data$TrustInstitutions_Gen)
  } else {
    data$trust_gen <- NA_real_
  }
  
  data
}

add_c19_scores <- function(data, c19_columns) {
  c19_numeric_cols <- character(0)
  for (col_name in c19_columns) {
    num_col <- paste0(col_name, "_numeric")
    data[[num_col]] <- c19_mapping_function(data[[col_name]])
    c19_numeric_cols <- c(c19_numeric_cols, num_col)
  }
  
  if ("C19Self_C19Risk_numeric" %in% names(data)) {
    data$c19_risk_numeric <- data$C19Self_C19Risk_numeric
  } else {
    data$c19_risk_numeric <- NA_real_
  }
  
  attitude_numeric_cols <- setdiff(c19_numeric_cols, "C19Self_C19Risk_numeric")
  if (length(attitude_numeric_cols) > 0) {
    data$attitude_score <- rowMeans(data[, attitude_numeric_cols, drop = FALSE], na.rm = TRUE)
    data$attitude_score[is.nan(data$attitude_score)] <- NA_real_
  } else {
    data$attitude_score <- NA_real_
  }
  
  data
}

df_scored <- add_c19_scores(add_trust_scores(df, trust_cols), c19self_cols)

score_predictors <- c("trust_score", "trust_gen", "c19_risk_numeric", "attitude_score")
pipelines <- list(
  raw_only = raw_predictors,
  raw_plus_scores = unique(c(raw_predictors, score_predictors))
)
default_pipeline <- "raw_only"

if (!(default_pipeline %in% names(pipelines))) {
  stop(sprintf("Default pipeline '%s' is not defined.", default_pipeline))
}

for (pipeline_name in names(pipelines)) {
  missing_pipeline_predictors <- setdiff(pipelines[[pipeline_name]], names(df_scored))
  if (length(missing_pipeline_predictors) > 0) {
    stop(sprintf(
      "Pipeline '%s' has missing predictors: %s",
      pipeline_name,
      paste(missing_pipeline_predictors, collapse = ", ")
    ))
  }
}

train_control <- caret::trainControl(method = "none")

train_xgb_manual <- function(train_data, target_col, predictors, nrounds = 100, max_depth = 4, eta = 0.1,
                             gamma = 0, colsample_bytree = 0.8, min_child_weight = 1, subsample = 0.8) {
  x_train <- stats::model.matrix(~ . - 1, data = train_data[, predictors, drop = FALSE])
  y_factor <- train_data[[target_col]]
  y_num <- as.integer(y_factor) - 1
  class_levels <- levels(y_factor)
  
  if (length(class_levels) < 2) {
    stop("xgbTree requires at least 2 outcome classes.")
  }
  
  params <- list(
    eta = eta,
    max_depth = max_depth,
    gamma = gamma,
    colsample_bytree = colsample_bytree,
    min_child_weight = min_child_weight,
    subsample = subsample,
    eval_metric = "mlogloss"
  )
  
  if (length(class_levels) == 2) {
    params$objective <- "binary:logistic"
  } else {
    params$objective <- "multi:softprob"
    params$num_class <- length(class_levels)
  }
  
  dtrain <- xgboost::xgb.DMatrix(data = x_train, label = y_num)
  fit <- xgboost::xgb.train(
    params = params,
    data = dtrain,
    nrounds = nrounds,
    verbose = 0
  )
  
  list(
    fit = fit,
    class_levels = class_levels,
    predictor_names = colnames(x_train)
  )
}

predict_xgb_manual <- function(model_obj, new_data, predictors) {
  x_test <- stats::model.matrix(~ . - 1, data = new_data[, predictors, drop = FALSE])
  
  missing_cols <- setdiff(model_obj$predictor_names, colnames(x_test))
  extra_cols <- setdiff(colnames(x_test), model_obj$predictor_names)
  
  if (length(missing_cols) > 0) {
    for (col in missing_cols) {
      x_test <- cbind(x_test, setNames(data.frame(0), col))
    }
  }
  if (length(extra_cols) > 0) {
    x_test <- x_test[, setdiff(colnames(x_test), extra_cols), drop = FALSE]
  }
  x_test <- x_test[, model_obj$predictor_names, drop = FALSE]
  
  raw_pred <- predict(model_obj$fit, newdata = x_test)
  lvls <- model_obj$class_levels
  
  if (length(lvls) == 2) {
    pred_idx <- ifelse(raw_pred >= 0.5, 2, 1)
  } else {
    prob_mat <- matrix(raw_pred, ncol = length(lvls), byrow = TRUE)
    pred_idx <- max.col(prob_mat, ties.method = "first")
  }
  
  factor(lvls[pred_idx], levels = lvls)
}

all_metrics <- list()
all_models <- list()
best_per_target <- list()

for (pipeline_name in names(pipelines)) {
  pipeline_predictors <- pipelines[[pipeline_name]]
  pipeline_metrics <- list()
  pipeline_models <- list()
  pipeline_best <- list()
  
  for (target_col in target_cols) {
    model_df <- df_scored[, c(target_col, pipeline_predictors)]
    model_df <- model_df[!is.na(model_df[[target_col]]) & model_df[[target_col]] != "", ]
    model_df <- model_df[stats::complete.cases(model_df), ]
    
    if (nrow(model_df) < 50) {
      warning(sprintf("Skipping %s [%s]: fewer than 50 usable rows.", target_col, pipeline_name))
      next
    }
    
    for (col_name in names(model_df)) {
      if (is.character(model_df[[col_name]])) {
        model_df[[col_name]] <- factor(model_df[[col_name]])
      }
    }
    model_df[[target_col]] <- droplevels(as.factor(model_df[[target_col]]))
    
    train_idx <- unlist(lapply(split(seq_len(nrow(model_df)), model_df[[target_col]]), function(idx) {
      n <- length(idx)
      sample(idx, size = max(1, floor(0.8 * n)))
    }), use.names = FALSE)
    
    train_data <- model_df[train_idx, , drop = FALSE]
    test_data <- model_df[-train_idx, , drop = FALSE]
    if (nrow(test_data) == 0) {
      warning(sprintf("Skipping %s [%s]: test set is empty after split.", target_col, pipeline_name))
      next
    }
    
    formula_obj <- as.formula(paste(target_col, "~", paste(pipeline_predictors, collapse = " + ")))
    target_results <- list()
    target_models <- list()
    
    for (model_name in model_names) {
      set.seed(20260225)
      
      fitted_model <- NULL
      preds <- NULL
      
      if (model_name == "xgbTree") {
        fitted_model <- tryCatch(
          train_xgb_manual(
            train_data = train_data,
            target_col = target_col,
            predictors = pipeline_predictors,
            nrounds = 100,
            max_depth = 4,
            eta = 0.1,
            gamma = 0,
            colsample_bytree = 0.8,
            min_child_weight = 1,
            subsample = 0.8
          ),
          error = function(e) {
            warning(sprintf("Model %s failed for %s [%s]: %s", model_name, target_col, pipeline_name, e$message))
            NULL
          }
        )
        
        if (!is.null(fitted_model)) {
          preds <- predict_xgb_manual(fitted_model, test_data, pipeline_predictors)
        }
      } else {
        train_args <- list(
          form = formula_obj,
          data = train_data,
          method = if (model_name == "rf") "rf" else "multinom",
          trControl = train_control
        )
        
        if (model_name == "rf") {
          train_args$tuneGrid <- data.frame(mtry = max(1, floor(sqrt(length(pipeline_predictors)))))
          train_args$ntree <- 300
        }
        if (model_name == "multinom") {
          train_args$trace <- FALSE
        }
        
        fitted_model <- tryCatch(
          do.call(caret::train, train_args),
          error = function(e) {
            warning(sprintf("Model %s failed for %s [%s]: %s", model_name, target_col, pipeline_name, e$message))
            NULL
          }
        )
        
        if (!is.null(fitted_model)) {
          preds <- predict(fitted_model, newdata = test_data)
        }
      }
      
      if (is.null(fitted_model) || is.null(preds)) {
        next
      }
      
      actual_factor <- factor(as.character(test_data[[target_col]]), levels = levels(train_data[[target_col]]))
      pred_factor <- factor(as.character(preds), levels = levels(actual_factor))
      cm <- caret::confusionMatrix(pred_factor, actual_factor)
      
      accuracy <- as.numeric(cm$overall[["Accuracy"]])
      kappa <- as.numeric(cm$overall[["Kappa"]])
      
      target_results[[model_name]] <- data.frame(
        pipeline = pipeline_name,
        target = target_col,
        model = model_name,
        rows_used = nrow(model_df),
        train_rows = nrow(train_data),
        test_rows = nrow(test_data),
        predictor_count = length(pipeline_predictors),
        accuracy = accuracy,
        kappa = kappa,
        stringsAsFactors = FALSE
      )
      
      target_models[[model_name]] <- fitted_model
      
      cat(sprintf(
        "Trained: %-16s | %-35s | model=%-8s | acc=%.4f | kappa=%.4f\n",
        pipeline_name,
        target_col,
        model_name,
        accuracy,
        kappa
      ))
    }
    
    if (length(target_results) < length(model_names)) {
      warning(sprintf("Not all models trained successfully for %s [%s].", target_col, pipeline_name))
      next
    }
    
    if (length(target_results) == 0) {
      warning(sprintf("No models trained successfully for %s [%s].", target_col, pipeline_name))
      next
    }
    
    metrics_df_target <- do.call(rbind, target_results)
    best_idx <- order(-metrics_df_target$accuracy, -metrics_df_target$kappa)[1]
    best_row <- metrics_df_target[best_idx, , drop = FALSE]
    best_model_name <- best_row$model[[1]]
    
    best_model <- target_models[[best_model_name]]
    imp_df <- NULL
    
    if (best_model_name == "xgbTree") {
      xgb_imp <- tryCatch(xgboost::xgb.importance(model = best_model$fit), error = function(e) NULL)
      if (!is.null(xgb_imp) && nrow(xgb_imp) > 0) {
        imp_df <- data.frame(
          feature = xgb_imp$Feature,
          score = xgb_imp$Gain,
          stringsAsFactors = FALSE
        )
      }
    } else {
      imp <- tryCatch(caret::varImp(best_model), error = function(e) NULL)
      if (!is.null(imp) && !is.null(imp$importance)) {
        imp_df <- imp$importance
        imp_df$feature <- rownames(imp_df)
        score_cols <- setdiff(names(imp_df), "feature")
        imp_df$score <- apply(imp_df[, score_cols, drop = FALSE], 1, max, na.rm = TRUE)
        imp_df <- imp_df[, c("feature", "score"), drop = FALSE]
      }
    }
    
    pipeline_metrics[[target_col]] <- metrics_df_target
    pipeline_models[[target_col]] <- target_models
    pipeline_best[[target_col]] <- best_row
  }
  
  all_metrics[[pipeline_name]] <- pipeline_metrics
  all_models[[pipeline_name]] <- pipeline_models
  best_per_target[[pipeline_name]] <- pipeline_best
}

if (length(all_metrics) == 0) {
  stop("No models were successfully trained for any target.")
}

flatten_list_df <- function(nested_list) {
  out <- list()
  for (outer_name in names(nested_list)) {
    inner <- nested_list[[outer_name]]
    if (length(inner) > 0) {
      out <- c(out, inner)
    }
  }
  do.call(rbind, out)
}

metrics_df <- flatten_list_df(all_metrics)
metrics_df <- metrics_df[order(metrics_df$pipeline, metrics_df$target, metrics_df$model), ]

best_df <- flatten_list_df(best_per_target)
best_df <- best_df[order(best_df$pipeline, best_df$target), ]

default_best_df <- best_df[best_df$pipeline == default_pipeline, , drop = FALSE]
default_best_df <- default_best_df[order(default_best_df$target), ]

if (nrow(default_best_df) == 0) {
  stop(sprintf("No best-model rows found for default pipeline '%s'.", default_pipeline))
}

raw_vs_scores_winner <- do.call(rbind, lapply(split(best_df, best_df$target), function(target_df) {
  target_df <- target_df[order(-target_df$accuracy, -target_df$kappa), ]
  target_df[1, c("target", "pipeline", "model", "accuracy", "kappa"), drop = FALSE]
}))
raw_vs_scores_winner <- raw_vs_scores_winner[order(raw_vs_scores_winner$target), ]

for (target_col in unique(default_best_df$target)) {
  best_row <- default_best_df[default_best_df$target == target_col, , drop = FALSE][1, , drop = FALSE]
  best_pipeline <- default_pipeline
  best_model_name <- best_row$model[[1]]
  best_model <- all_models[[best_pipeline]][[target_col]][[best_model_name]]
  
  imp_df <- NULL
  if (best_model_name == "xgbTree") {
    xgb_imp <- tryCatch(xgboost::xgb.importance(model = best_model$fit), error = function(e) NULL)
    if (!is.null(xgb_imp) && nrow(xgb_imp) > 0) {
      imp_df <- data.frame(feature = xgb_imp$Feature, score = xgb_imp$Gain, stringsAsFactors = FALSE)
    }
  } else {
    imp <- tryCatch(caret::varImp(best_model), error = function(e) NULL)
    if (!is.null(imp) && !is.null(imp$importance)) {
      imp_df <- imp$importance
      imp_df$feature <- rownames(imp_df)
      score_cols <- setdiff(names(imp_df), "feature")
      imp_df$score <- apply(imp_df[, score_cols, drop = FALSE], 1, max, na.rm = TRUE)
      imp_df <- imp_df[, c("feature", "score"), drop = FALSE]
    }
  }
  
  if (!is.null(imp_df)) {
    imp_df <- imp_df[order(-imp_df$score), c("feature", "score"), drop = FALSE]
    imp_df <- head(imp_df, 15)
    
    safe_target <- gsub("[^A-Za-z0-9_]+", "_", target_col)
    imp_file <- file.path(plots_dir, sprintf("importance_%s.png", safe_target))
    
    p_imp <- ggplot2::ggplot(
      imp_df,
      ggplot2::aes(x = reorder(feature, score), y = score)
    ) +
      ggplot2::geom_col(fill = "steelblue") +
      ggplot2::coord_flip() +
      ggplot2::labs(
        title = sprintf("Variable Importance (%s best: %s | %s)", target_col, best_model_name, best_pipeline),
        x = "Feature",
        y = "Importance"
      ) +
      ggplot2::theme_minimal()
    
    ggplot2::ggsave(filename = imp_file, plot = p_imp, width = 9, height = 6, dpi = 150)
  }
}

plot_df <- metrics_df
plot_df$model <- factor(plot_df$model, levels = c("rf", "multinom", "xgbTree"))
plot_df$pipeline <- factor(plot_df$pipeline, levels = c("raw_only", "raw_plus_scores"))

p_acc <- ggplot2::ggplot(
  plot_df,
  ggplot2::aes(x = target, y = accuracy, fill = model)
) +
  ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.85), width = 0.8) +
  ggplot2::facet_wrap(~ pipeline) +
  ggplot2::labs(
    title = "Classifier Accuracy by Group Target and Pipeline",
    x = "Group Target",
    y = "Accuracy",
    fill = "Model"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))

comparison_plot_file <- file.path(plots_dir, "classifier_comparison_plot.png")
ggplot2::ggsave(comparison_plot_file, p_acc, width = 14, height = 7, dpi = 150)

p_kappa <- ggplot2::ggplot(
  plot_df,
  ggplot2::aes(x = model, y = target, fill = kappa)
) +
  ggplot2::geom_tile(color = "white") +
  ggplot2::facet_wrap(~ pipeline) +
  ggplot2::scale_fill_gradient2(low = "firebrick", mid = "khaki", high = "darkgreen", midpoint = 0) +
  ggplot2::labs(
    title = "Kappa Heatmap by Model, Group Target, and Pipeline",
    x = "Model",
    y = "Group Target",
    fill = "Kappa"
  ) +
  ggplot2::theme_minimal()

kappa_heatmap_file <- file.path(plots_dir, "kappa_heatmap.png")
ggplot2::ggsave(kappa_heatmap_file, p_kappa, width = 10, height = 7, dpi = 150)

full_metrics_csv <- file.path(cleaned_data_dir, "group_classifier_full_metrics.csv")
best_per_pipeline_csv <- file.path(cleaned_data_dir, "group_classifier_best_per_pipeline.csv")
raw_vs_scores_winner_csv <- file.path(cleaned_data_dir, "group_classifier_raw_vs_scores_winner.csv")

write.csv(metrics_df, full_metrics_csv, row.names = FALSE)
write.csv(best_df, best_per_pipeline_csv, row.names = FALSE)
write.csv(raw_vs_scores_winner, raw_vs_scores_winner_csv, row.names = FALSE)

cat("\n--- Full Model Summary ---\n")
print(metrics_df)

cat("\n--- Best Model per Group and Pipeline ---\n")
print(best_df)

cat(sprintf("\n--- Default Global Choice (%s): Best Model per Group ---\n", default_pipeline))
print(default_best_df)

cat("\n--- Raw vs Raw+Scores Winner per Group ---\n")
print(raw_vs_scores_winner)

all_results <- list(
  run_date = as.character(Sys.Date()),
  targets = target_cols,
  default_pipeline = default_pipeline,
  predictors = list(
    raw_only = raw_predictors,
    raw_plus_scores = pipelines$raw_plus_scores
  ),
  score_features = score_predictors,
  pipelines = names(pipelines),
  metrics = metrics_df,
  best_models = best_df,
  best_models_default = default_best_df,
  raw_vs_scores_winner = raw_vs_scores_winner,
  models = all_models,
  output_files = list(
    comparison_plot = comparison_plot_file,
    kappa_heatmap = kappa_heatmap_file,
    full_metrics_csv = full_metrics_csv,
    best_per_pipeline_csv = best_per_pipeline_csv,
    raw_vs_scores_winner_csv = raw_vs_scores_winner_csv
  )
)

all_results_file <- file.path(cleaned_data_dir, "group_classifier_all_results.rds")
saveRDS(all_results, all_results_file)

cat(sprintf("\nSaved all model objects and metrics to: %s\n", all_results_file))