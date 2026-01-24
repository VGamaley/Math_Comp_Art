# 04_projection.R
project_ts <- function(ts, pca_model, w) {
  X <- aggregate_window(ts, w)
  predict(pca_model, X)[, 1:2]
}

