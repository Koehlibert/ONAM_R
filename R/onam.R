#' Fit orthogonal neural additive model
#'
#' @description
#' Fits an interpretable neural additive model with post hoc orthogonalization
#' for a given network architecture and user-specified feature sets.
#'
#' @param formula Formula for model fitting. Specify deep parts with the same
#' name as `list_of_deep_models`.
#' @param list_of_deep_models List of named models used in `model_formula`.
#' Simple fully connected model architectures can be created using
#' \code{\link{build_dnn}}. When specifying a custom architecture, architectures
#' must accept both single inputs and input lists (see example).
#' @param data Data to be fitted
#' @param model Prediction model that is to be explained. Output of the model as
#' returned from `prediction_function(model)` will be used as model output. If
#' `NULL`(default), the outcome has to be present in `data`.
#' @param prediction_function Prediction function to be used to generate the
#' outcome. Only used if `model` is specified. If `NULL`(default), S3-method
#' based on the `model` argument is used.
#' @param model_data Data used for generating predictions of `model`. Necessary
#' for some models that require specific data formats, i.e. xgboost.
#' If `NULL`(default), `data` is used. Only used if `model` is specified.
#' @param categorical_features Vector of feature names of categorical features.
#' @param target Target of prediction task. Can be either "continuous" or
#' "binary". For "continuous"(default), an additive model for the prediction of
#' a continuous outcome is fitted. For "binary", a binary classification with
#' sigmoid activation in the last layer is fitted.
#' @param scale_inputs If `TRUE`(default), continuous (non-categorical)
#' features are standardized (zero mean, unit variance) before training,
#' since network training is sensitive to input scale. Scaling is reversible
#' and only affects the internal representation used for fitting/prediction;
#' `object$data`, predictions, and plots are always on the original scale.
#' @param scale_outputs If `TRUE`(default) and `target = "continuous"`, the
#' outcome is standardized (zero mean, unit variance) before training.
#' Predictions and feature effects are transformed back to the original
#' outcome scale afterwards. Ignored for `target = "binary"`.
#' @param epochs Number of epochs to train the model. See
#' \code{\link[keras3]{fit}} for details.
#' @param learning_rate Learning rate for model fitting. See
#' \code{\link[keras3]{compile}} for details.
#' @param n_ensemble Number of orthogonal neural additive model ensembles
#' @param n_cores Number of parallel worker processes used to fit ensemble
#' members. If `1`(default), ensemble members are fitted sequentially. If
#' greater than `1`, up to `n_cores` ensemble members are fitted concurrently
#' in separate worker processes (via \code{\link[parallel]{makeCluster}}).
#' @param callback Callback to be called during training. See
#' \code{\link[keras3]{fit}} for details.
#' @param seed Random seed used by R, python, numpy, and backend framework.
#' Each ensemble member `i` uses `seed + i` (via
#' \code{\link[keras3]{set_random_seed}}) to ensure reproducibility regardless of
#' sequential or parallel fitting of ensemble members.
#' @param progresstext Show model fitting progress. If `TRUE`, shows current
#' number of ensemble being fitted
#' @param verbose Verbose argument for internal model fitting. Used for
#' debugging. See \code{\link[keras3]{fit}} for
#' details.
#' @importFrom keras3 fit
#' @returns Returns a model object of class \code{onam}, containing all ensemble
#' members, ensemble weights, and main and interaction effect outputs.
#' @examplesIf reticulate::py_module_available(tensorflow)
#' # Basic example for a simple ONAM-model
#' # Create training data
#' n <- 1000
#' x1 <- runif(n, -2, 2)
#' x2 <- runif(n, -2, 2)
#' y <- sin(x1) + ifelse(x2 > 0, pweibull(x2, shape = 3),
#'   pweibull(-x2, shape = 0.5)) +
#'   x1 * x2
#' data_train <- cbind(x1, x2, y)
#' # Define model
#' model_formula <- y ~ mod1(x1) + mod1(x2) +
#'   mod1(x1, x2)
#' mod1 <- function(inputs) {
#'   # `inputs` is a list of shared feature inputs for interaction terms
#'   combined <- if (is.list(inputs)) layer_concatenate(inputs) else inputs
#'   outputs <- combined %>%
#'     layer_dense(units = 16, activation = "gelu") %>%
#'  layer_dense(units = 8, activation = "linear",
#'              use_bias = TRUE) %>%
#'  layer_dense(units = 1, activation = "linear",
#'              use_bias = TRUE)
#'  keras_model(inputs, outputs)
#' }
#' list_of_deep_models <- list(mod1 = mod1)
#' # Fit model
#' mod <- onam(model_formula, list_of_deep_models,
#'             data_train, n_ensemble = 1, epochs = 10)
#' summary(mod)
#' @details For more details see
#' Koehler et al. (2025) <doi:10.1038/s44387-025-00033-7>.
#' @export onam
onam <- function(formula,
                 list_of_deep_models,
                 data,
                 model = NULL,
                 prediction_function = NULL,
                 model_data = NULL,
                 categorical_features = NULL,
                 target = "continuous",
                 scale_inputs = TRUE,
                 scale_outputs = TRUE,
                 n_ensemble = 10,
                 n_cores = 1,
                 epochs = 500,
                 learning_rate = 0.001,
                 callback = NULL,
                 seed = NULL,
                 progresstext = FALSE,
                 verbose = 0) {
  time_call <- Sys.time()
  if (!require_keras()) {
    invisible(return(NULL))
  }
  inputs <- as.list(environment())
  inputs$time_call <- NULL
  check_inputs_onam(inputs)
  feature_names <- colnames(data)
  model_info <-
    get_theta(formula,
              list_of_deep_models,
              feature_names,
              categorical_features,
              target)
  cat_counts <- get_category_counts(categorical_features, data)
  y <-
    get_output(model,
               prediction_function,
               model_data,
               data,
               target,
               model_info)
  check_y_features(data, y, model_info, target, model)
  term_feature_names <-
    get_all_term_feature_names(model_info) %>% unlist() %>% unique()
  feature_scaling <- if (scale_inputs) {
    compute_feature_scaling(data, term_feature_names, categorical_features)
  } else {
    NULL
  }
  output_scaling <- if (scale_outputs && target == "continuous") {
    compute_output_scaling(y)
  } else {
    NULL
  }
  y_fit <- scale_output(y, output_scaling)
  data_fit <-
    prepare_data(data, model_info, categorical_features, feature_scaling)
  time_setup <- as.numeric(difftime(Sys.time(), time_call, units = "secs"))
  if (n_cores > 1 && n_ensemble > 1) {
    parallel_result <- fit_ensemble_parallel(
      n_ensemble = n_ensemble,
      n_cores = n_cores,
      model_info = model_info,
      list_of_deep_models = list_of_deep_models,
      categorical_features = categorical_features,
      cat_counts = cat_counts,
      target = target,
      learning_rate = learning_rate,
      data_fit = data_fit,
      y_fit = y_fit,
      epochs = epochs,
      callback = callback,
      verbose = verbose,
      seed = seed,
      progresstext = progresstext
    )
    ensemble <- parallel_result$ensemble
    time_training <- parallel_result$time_training
    time_orthogonalization_members <-
      parallel_result$time_orthogonalization_members
    independent_columns_members <- parallel_result$independent_columns_members
  } else {
    ensemble <- list()
    time_training <- numeric(n_ensemble)
    time_orthogonalization_members <- numeric(n_ensemble)
    independent_columns_members <- vector("list", n_ensemble)
    for (i in 1:n_ensemble) {
      if (progresstext) {
        show_progress(i, n_ensemble)
      }
      member_result <- fit_ensemble_member(
        i,
        model_info,
        list_of_deep_models,
        categorical_features,
        cat_counts,
        target,
        learning_rate,
        data_fit,
        y_fit,
        epochs,
        callback,
        verbose,
        seed = seed
      )
      time_training[i] <- member_result$time_training
      time_orthogonalization_members[i] <- member_result$time_orthogonalization
      independent_columns_members[[i]] <- member_result$independent_columns
      ensemble[[i]] <- member_result$pho_result
    }
  }
  model_list_pho <- list(
    ensemble = ensemble,
    model_info = model_info,
    data = data,
    categorical_features = categorical_features,
    feature_scaling = feature_scaling,
    output_scaling = output_scaling
  )
  data_model_eval <-
    evaluate_onam_pre(model_list_pho)
  time_ortho_ensemble_start <- Sys.time()
  pho_ensemble_list <- pho_ensemble(data_model_eval, model_info)
  time_orthogonalization_ensemble <-
    as.numeric(difftime(Sys.time(), time_ortho_ensemble_start, units = "secs"))
  w_post_ensemble <- pho_ensemble_list[[1]]
  outputs_post_ensemble <-
    backtransform_effects(pho_ensemble_list[[2]], output_scaling)
  independent_columns_ensemble <- pho_ensemble_list[[3]]
  predictions <- rowSums(outputs_post_ensemble)
  out <- c(
    model_list_pho,
    call = match.call(),
    w_post_ensemble = list(w_post_ensemble),
    feature_effects = list(outputs_post_ensemble),
    predictions = list(predictions),
    predictions_prob = if (target == "binary") {
      list(1 / (1 + exp(-predictions)))
    } else {
      list(NULL)
    },
    y = list(y)
  )
  class(out) <- "onam"
  time_total <- as.numeric(difftime(Sys.time(), time_call, units = "secs"))
  attr(out, "computation_time") <- list(
    total = time_total,
    setup = time_setup,
    training = time_training,
    orthogonalization = list(members = time_orthogonalization_members, ensemble = time_orthogonalization_ensemble)
  )
  attr(out, "independent_columns") <- list(members = independent_columns_members, ensemble = independent_columns_ensemble)
  out
}
#R-squared (coefficient of determination) of predictions against y
r_squared <- function(y, predictions) {
  1 - sum((y - predictions)^2) / sum((y - mean(y))^2)
}
#' Get summary of an onam object
#'
#' @description
#' generates a summary of a fitted `onam` object including
#' information on ensembling strategy and performance metrics such as
#' R-squared (or AUC for binary outcomes) and degree of interpretability
#'
#' @param object onam object of class `onam` as returned from
#' \code{\link{onam}} to be summarized
#' @param x object of class \code{\link{summary.onam}}.
#' @param ... further arguments passed to or from other methods.
#' @returns Gives summary of the `onam` object, including model inputs, number
#' of ensembles, R-squared (or AUC for binary outcomes) of model output and
#' original outcome variable, and interpretability metrics i_1 and i_2
#' @details
#' For examples see \code{\link[=onam]{example(onam)}}
#' @method summary onam
#' @export
summary.onam <- function(object, ...) {
  decomp <- var_decomp(object)$decomp

  if (object$model_info$target == "continuous") {
    convergence_metric <- r_squared(object$y, object$predictions)
    conv_met_attr <- "r2"
  } else {
    if (is.numeric(object$y) && !is.integer(object$y))
    {
      convergence_metric <- r_squared(object$y, object$predictions_prob)
      conv_met_attr <- "r2_p"
    } else
    {
      convergence_metric <- pROC::auc(object$y, object$predictions_prob)
      conv_met_attr <- "auc"
    }
  }
  res <- list(
    call = object$call,
    formula = object$model_info$model_formula,
    n_ensemble = length(object$ensemble),
    conv_metric = convergence_metric,
    i_1 = decomp["1"],
    i_2 = decomp["2"],
    degree_expl = sum(decomp[c("1", "2")])
  )
  class(res) <- "summary.onam"
  attr(res, "target") <- object$model_info$target
  attr(res, "conv_met") <- conv_met_attr
  res
}

#' @rdname summary.onam
#' @method print summary.onam
#' @export
print.summary.onam <- function(x, ...) {
  cat("\nCall:\n")
  print(x$call)
  cat("\nFormula:\n")
  print(x$formula, showEnv = FALSE)
  resp <- if (!is.null(x$call$model)) {
    paste0("predictions of ", deparse(x$call$model))
  } else
  {
    deparse(x$formula[[2]])
  }
  if (attr(x, "conv_met") == "r2") {
    cat(
      "\nR-squared of model prediction with ",
      resp,
      ": ",
      round(x$conv_metric, 4),
      sep = ""
    )
  } else if (attr(x, "conv_met") == "r2_p") {
    cat(
      "\nR-squared of onam probabilities with original model predicted probabilities: ",
      round(x$conv_metric, 4),
      sep = ""
    )
  } else  if (attr(x, "conv_met") == "auc") {
    cat("\nPrediction AUC: ", round(x$conv_metric, 4), sep = "")
  }
  cat("\nNumber of ensemble members: ", x$n_ensemble)
  cat("\nI_1: ",
      round(x$i_1, digits = 4),
      "; I_2:  ",
      round(x$i_2, digits = 4),
      sep = "")
  cat("\nDegree of interpretability: ",
      round(x$degree_expl, digits = 4),
      sep = "")
  invisible(x)
}
