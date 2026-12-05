#Get submodel until penultimate layer. A wrapper is fitted around the user
#defined model, so that the second last layer has to be extracted.
get_intermediate_model <-
  function(model,
           idx_layer = NULL) {
    nested <- utils::tail(model$layers, 1)[[1]]
    combined <- utils::tail(model$layers, 2)[[1]]$output
    if (is.null(idx_layer)) {
      idx_layer <- length(nested$layers) - 1
    }
    x <- combined
    for (i in seq(2, idx_layer)) {
      x <- nested$layers[[i]](x)
    }
    keras3::keras_model(model$input, x)
  }
#the user's architecture's own final layer, nested one level down (see
#`get_intermediate_model()`)
get_final_layer <- function(model) {
  nested <- utils::tail(model$layers, 1)[[1]]
  utils::tail(nested$layers, 1)[[1]]
}
#Moore-Penrose pseudoinverse of (possibly rank-deficient) m. Returns projection
#matrix along with its rank and `kept` (indices of columns that QR pivoting
#selected as basis for that rank
pinv <- function(m, tol = 1e-7) {
  h <- crossprod(m)
  qr_res <- qr(h, tol = tol)
  rank <- qr_res$rank
  if (rank == 0) {
    return(list(proj = matrix(0, ncol(m), nrow(m)), rank = rank, kept = integer(0)))
  }
  pivot <- qr_res$pivot[seq_len(rank)]
  s <- svd(m[, pivot, drop = FALSE])
  keep <- s$d > max(s$d) * sqrt(.Machine$double.eps)
  proj_reduced <-
    s$v[, keep, drop = FALSE] %*% (t(s$u[, keep, drop = FALSE]) / s$d[keep])
  proj <- matrix(0, ncol(m), nrow(m))
  proj[pivot, ] <- proj_reduced
  list(proj = proj, rank = rank, kept = pivot)
}
#get list of all submodel indices in model_info$theta
get_model_idx_list <- function(model_info) {
  lapply(seq_along(model_info$theta),
         function(idx_order_inter)
           lapply(seq_along(model_info$theta[[idx_order_inter]]),
                  function(x)
                    c(idx_order_inter, x))) %>%
    unlist(recursive = FALSE)
}
#get penultimate output for all submodels
get_u <- function(model_list,
                  model_idx_list,
                  model_info,
                  data) {
  data_dictionary <- get_data_dictionary(model_info)
  get_bias_helper <- function(model) {
    get_final_layer(model)$use_bias
  }
  u_list <-
    lapply(seq_along(model_idx_list),
           function(idx) {
             term_data <-
               get_term_data(data, data_dictionary[[model_idx_list[[idx]]]])
             input <- model_list[[model_idx_list[[idx]]]] %>%
               get_intermediate_model() %>%
               stats::predict(term_data,
                              verbose = 0)
             if (get_bias_helper(model_list[[model_idx_list[[1]]]])) {
               input <- cbind(input, 1)
             }
             return(input)
           })
  u_dims <-
    lapply(seq_along(u_list),
           function(idx_model)
             ncol(u_list[[idx_model]]))
  u <- unlist(u_list) %>%
    matrix(ncol =
             sum(u_dims %>% unlist()))
  u <- cbind(u, 1)
  u_idx_list <- list(1:u_dims[[1]])
  for (idx in seq_along(u_dims)[-1]) {
    idx_last <- u_idx_list[[idx - 1]][u_dims[[idx - 1]]]
    u_idx_list[[idx]] <- (idx_last + 1):(idx_last + u_dims[[idx]])
  }
  list(u = u,
       u_dims = u_dims,
       u_idx_list = u_idx_list)

}
#get list of weights in last layer of each subfunction
get_w_list <- function(model_list,
                       model_idx_list,
                       model_info,
                       u_idx_list) {
  w_list_sep <- lapply(seq_along(model_idx_list),
                       function(idx) {
                         weights <- model_list[[model_idx_list[[idx]]]] %>%
                           get_final_layer() %>%
                           keras3::get_weights()
                         return(unlist(weights))
                       })
  w <- c(unlist(w_list_sep), 0)
  lapply(seq_along(w_list_sep),
         function(idx_model) {
           tmp_w <- w
           tmp_w[-u_idx_list[[idx_model]]] <- 0
           return(tmp_w)
         })
}
#get model orders based on model index list
get_model_order <- function(model_idx_list) {
  lapply(model_idx_list,
         function(idx_model)
           idx_model[1]) %>% unlist()
}
#Count how many columns of effect are kept after qr pivoting.
count_kept_per_effect <- function(kept, local_effect, effect_positions) {
  kept_effect <- local_effect[kept]
  vapply(effect_positions,
         function(pos) sum(kept_effect == pos, na.rm = TRUE),
         integer(1))
}
#post hoc orthogonalization of fitted submodels
pho <- function(model_list, model_info, data_fit) {
  model_idx_list <- get_model_idx_list(model_info)
  u_object <-
    get_u(model_list, model_idx_list, model_info, data_fit)
  w_list <-
    get_w_list(model_list, model_idx_list, model_info,
               u_object$u_idx_list)
  w_list_old <- w_list
  model_order <- get_model_order(model_idx_list)
  effect_names <- get_all_effect_names(model_info)[seq_along(model_idx_list)]
  independent_columns <-
    stats::setNames(rep(NA_integer_, length(effect_names)), effect_names)
  #Iterate over interaction depth
  for (idx_ortho in 2:(length(model_info$theta))) {
    if (length(model_info$theta) == 1) {
      break
    }
    list_idx_order_lower <- which(model_order >= idx_ortho)
    idx_rel <- c(u_object$u_idx_list[list_idx_order_lower] %>%
      unlist(), ncol(u_object$u))
    tmp_u_reduced <- u_object$u[, idx_rel]
    pinv_res <- pinv(tmp_u_reduced)
    proj <- pinv_res$proj
    local_dims <- unlist(u_object$u_dims[list_idx_order_lower])
    local_effect <- c(rep(list_idx_order_lower, times = local_dims), NA)
    kept_counts <-
      count_kept_per_effect(pinv_res$kept, local_effect, list_idx_order_lower)
    nm <- effect_names[list_idx_order_lower]
    independent_columns[nm] <-
      ifelse(is.na(independent_columns[nm]),
             kept_counts,
             pmin(independent_columns[nm], kept_counts))
    list_idx_order_higher <- which(model_order == (idx_ortho - 1))
    outputs_list <-
      lapply(list_idx_order_higher,
             function(idx_order_higher) {
               return(u_object$u %*%
                        w_list[[idx_order_higher]])
             })
    z_list <-
      lapply(outputs_list,
             function(outputs) {
               z <- rep(0, ncol(u_object$u))
               z[idx_rel] <- as.vector(proj %*% outputs)
               z
             })
    for (idx_order_higher in seq_along(list_idx_order_higher)) {
      idx_model <- list_idx_order_higher[[idx_order_higher]]
      w_list[[idx_model]] <-
        w_list[[idx_model]] -
        z_list[[idx_order_higher]]
    }
    for (idx_order_lower in list_idx_order_lower) {
      tmp_weight_update <-
        rep(0, u_object$u_dims[[idx_order_lower]])
      for (idx_order_higher in seq_along(list_idx_order_higher)) {
        tmp_weight_update <-
          tmp_weight_update +
          z_list[[idx_order_higher]][u_object$u_idx_list[[idx_order_lower]]]
      }
      weight_update <- rep(0, ncol(u_object$u))
      weight_update[u_object$u_idx_list[[idx_order_lower]]] <-
        tmp_weight_update
      w_list[[idx_order_lower]] <-
        w_list[[idx_order_lower]] + weight_update
    }
  }
  allOutputMeans <-
    lapply(seq_along(model_idx_list),
           function(idx_model) {
             u_object$u %*%
               w_list[[idx_model]] %>% mean()
           })
  #Center every subfunction, move mean into intercept effect
  w_list <-
    lapply(seq_along(w_list),
           function(w_Idx) {
             tmp_w <- w_list[[w_Idx]]
             tmp_w[length(tmp_w)] <- -allOutputMeans[[w_Idx]]
             tmp_w
           })
  w_intercept <- rep(0, length(w_list[[1]]))
  w_intercept[length(w_intercept)] <- sum(unlist(allOutputMeans))
  w_list <- c(w_list, list(w_intercept))
  w_list_old <- c(w_list_old, list(rep(0, length(w_list_old[[1]]))))
  list(
    model_list = model_list,
    w_list = w_list,
    u_dims = u_object$u_dims,
    w_list_old = w_list_old,
    independent_columns = independent_columns
  )
}
show_progress <- function(i, n_ensemble) {
  cat('\r', paste0("Fitting model ", i, " of ", n_ensemble))
  utils::flush.console()
}
#post hoc orthogonalization of fitted (and  separately orthogonalized) ensemble
#members
pho_ensemble <- function(data_model_eval, model_info) {
  n_ensemble <- max(data_model_eval$data_predictions$model)
  data <- data_model_eval$data
  n <- nrow(data)
  model_idx_list <- get_model_idx_list(model_info)
  model_order <- get_model_order(model_idx_list)
  n_models <- length(model_order)
  u_all <- unlist(data_model_eval$predictions_features_ensemble) %>%
    matrix(nrow = n)
  #Last column holds the (constant) intercept effect
  u <- u_all[, seq_len(n_models), drop = FALSE]
  u_intercept <- u_all[, n_models + 1]
  w <- diag(1, nrow = n_models)
  effect_names <-
    names(data_model_eval$predictions_features_ensemble)[seq_len(n_models)]
  independent_columns <-
    stats::setNames(rep(NA_integer_, n_models), effect_names)
  #Iterate over interaction depth
  for (idx_ortho in 2:(length(model_info$theta))) {
    list_idx_order_lower <- which(model_order >= idx_ortho)
    tmp_u_reduced <- u[, list_idx_order_lower, drop = FALSE]
    pinv_res <- pinv(tmp_u_reduced)
    proj <- pinv_res$proj
    kept_counts <-
      count_kept_per_effect(pinv_res$kept, list_idx_order_lower,
                            list_idx_order_lower)
    nm <- effect_names[list_idx_order_lower]
    independent_columns[nm] <-
      ifelse(is.na(independent_columns[nm]),
             kept_counts,
             pmin(independent_columns[nm], kept_counts))
    list_idx_order_higher <- which(model_order == (idx_ortho - 1))
    outputs_list <-
      lapply(list_idx_order_higher,
             function(idx_order_higher) {
               return(u %*% w[, idx_order_higher])
             })
    z_list <-
      lapply(outputs_list,
             function(outputs) {
               z <- rep(0, n_models)
               z[list_idx_order_lower] <- as.vector(proj %*% outputs)
               z
             })
    for (idx_order_higher in seq_along(list_idx_order_higher)) {
      idx_model <- list_idx_order_higher[[idx_order_higher]]
      w[, idx_model] <-
        w[, idx_model] -
        z_list[[idx_order_higher]]
    }
    for (idx_order_lower in list_idx_order_lower) {
      tmp_weight_update <- 0
      for (idx_order_higher in seq_along(list_idx_order_higher)) {
        tmp_weight_update <-
          tmp_weight_update +
          z_list[[idx_order_higher]][idx_order_lower]
      }
      w[idx_order_lower, idx_order_lower] <-
        w[idx_order_lower, idx_order_lower] + tmp_weight_update
    }
  }
  outputs_post_ensemble <-
    cbind(u %*% w, u_intercept)
  w_full <- rbind(cbind(w, rep(0, n_models)),
                  c(rep(0, n_models), 1))
  colnames(outputs_post_ensemble) <-
    names(data_model_eval$predictions_features_ensemble)
  list(w_full, outputs_post_ensemble, independent_columns)
}
#' @importFrom dplyr %>%
#' @export
NULL
