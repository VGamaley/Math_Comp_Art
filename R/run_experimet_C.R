# ============================================================
# Experiment C
# Dynamic metrics of PCA trajectories
# ============================================================

library(purrr)

# --- 1. Імпорт даних ----------------------------------------

import_collection <- function(path) {
  files <- list.files(path, pattern = "\\.txt$", full.names = TRUE)
  files %>%
    map(~ scan(.x, quiet = TRUE)) %>%
    keep(~ length(.) > 0)
}

ts_list <- import_collection("../data")

# --- 2. Вибір найдовшого ряду -------------------------------

ts_lengths <- map_int(ts_list, length)
idx_longest <- which.max(ts_lengths)
ts_long <- ts_list[[idx_longest]]

# --- 3. Агрегати X₁–X₆ (1-в-1 зі статтею) -------------------

compute_features <- function(ts_window) {
  c(
    mean(ts_window),
    median(ts_window),
    sd(ts_window),
    min(ts_window),
    max(ts_window),
    max(ts_window) - min(ts_window)
  )
}

build_windows <- function(ts, w, shift) {
  starts <- seq(1, length(ts) - w + 1, by = shift)
  X <- map(starts, ~ compute_features(ts[.x:(.x + w - 1)]))
  X <- do.call(rbind, X)
  colnames(X) <- paste0("X", 1:6)
  as.data.frame(X)
}

# --- 4. Проєкція у PCA-простір ------------------------------

project_to_pca <- function(X, pca_model) {
  Xc <- scale(
    X,
    center = pca_model$center,
    scale = FALSE
  )
  Xc %*% pca_model$rotation[, 1:2]
}

# PCA вже навчена в Experiment A
# res$pca має бути в середовищі
pca_model <- res$pca

# --- 5. Побудова траєкторій --------------------------------

w <- 10

X_overlap <- build_windows(ts_long, w = w, shift = 1)
Z_overlap <- project_to_pca(X_overlap, pca_model)

X_no <- build_windows(ts_long, w = w, shift = w)
Z_no <- project_to_pca(X_no, pca_model)

# --- 6. Динамічні метрики ----------------------------------

# source("../R/06_dynamic_metrics.R")

metrics_overlap <- trajectory_metrics(Z_overlap)
metrics_no_overlap <- trajectory_metrics(Z_no)

# --- 7. Результат ------------------------------------------

experiment_C <- list(
  params = list(
    w = w
  ),
  overlap = list(
    Z = Z_overlap,
    metrics = metrics_overlap
  ),
  no_overlap = list(
    Z = Z_no,
    metrics = metrics_no_overlap
  )
)

# experiment_C
# 
# 
# ## PCA-траєкторії
# 
# ### Перекриті вікна
# 
# # *(w = 10, зсув = 1)*
# 
# 
# Z_overlap <- experiment_C$overlap$Z
# 
# plot(
#   Z_overlap[, 1], Z_overlap[, 2],
#   type = "o",
#   pch = 16,
#   cex = 0.5,
#   xlab = expression(Z[1]),
#   ylab = expression(Z[2]),
#   main = "PCA-траєкторія: перекриті вікна"
# )
# 
# abline(h = 0, v = 0, lty = 2, col = "gray")
# 
# 
# 
# ### Неперекриті вікна
# 
# # *(w = 10, зсув = 10)*
# 
# Z_no <- experiment_C$no_overlap$Z
# 
# plot(
#   Z_no[, 1], Z_no[, 2],
#   type = "o",
#   pch = 16,
#   cex = 0.8,
#   xlab = expression(Z[1]),
#   ylab = expression(Z[2]),
#   main = "PCA-траєкторія: неперекриті вікна"
# )
# 
# text(
#   Z_no[, 1], Z_no[, 2],
#   labels = seq_len(nrow(Z_no)),
#   pos = 3,
#   cex = 0.7
# )
# 
# abline(h = 0, v = 0, lty = 2, col = "gray")
# 
# 
# ## Динамічні метрики
# 
# # Наведені нижче метрики точно відповідають формулам (33)–(36),  
# # запропонованим у розділі 2.5.
# 
# 
# metrics_table <- data.frame(
#   Режим = c("Перекриті вікна", "Неперекриті вікна"),
#   Довжина_траєкторії_L = c(
#     experiment_C$overlap$metrics$length,
#     experiment_C$no_overlap$metrics$length
#   ),
#   Середня_швидкість_v = c(
#     experiment_C$overlap$metrics$mean_speed,
#     experiment_C$no_overlap$metrics$mean_speed
#   ),
#   Середній_кут_theta = c(
#     experiment_C$overlap$metrics$mean_angle,
#     experiment_C$no_overlap$metrics$mean_angle
#   )
# )
# 
# metrics_table







