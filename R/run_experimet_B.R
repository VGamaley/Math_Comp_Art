# # 1️⃣ Імпорт даних і вибір найдовшого ряду
# 
# library(purrr)
# library(rio)
# 
# # Імпорт колекції часових рядів
# import_collection <- function(path) {
#   files <- list.files(path, pattern = "\\.txt$", full.names = TRUE)
#   
#   files %>%
#     map(~ scan(.x, quiet = TRUE)) %>%
#     keep(~ length(.) > 0)
# }
# 
# ts_list <- import_collection("../data")
# 
# # Довжини всіх часових рядів
# ts_lengths <- map_int(ts_list, length)
# 
# summary(ts_lengths)
# 
# # Найдовший ряд
# idx_longest <- which.max(ts_lengths)
# ts_long <- ts_list[[idx_longest]]
# 
# length(ts_long)
# 
# # 2️⃣ Агрегати (X₁–X₆) — без змін
# 
# compute_features <- function(ts_window) {
#   c(
#     mean(ts_window),
#     median(ts_window),
#     sd(ts_window),
#     min(ts_window),
#     max(ts_window),
#     max(ts_window) - min(ts_window)
#   )
# }
# 
# 
# # 3️⃣ Формування вікон із керованим зсувом (ключовий момент!)
# 
# build_windows <- function(ts, w, step) {
#   T <- length(ts)
#   starts <- seq(1, T - w + 1, by = step)
#   
#   lapply(starts, function(s) {
#     ts[s:(s + w - 1)]
#   })
# }
# 
# 
# # 4️⃣ Матриця агрегованих ознак X
# 
# 
# build_feature_matrix <- function(ts, w, step) {
#   windows <- build_windows(ts, w, step)
#   
#   X <- do.call(
#     rbind,
#     lapply(windows, compute_features)
#   )
#   
#   colnames(X) <- paste0("X", 1:6)
#   as.data.frame(X)
# }
# 
# 
# # 5️⃣ PCA — навчена раніше (з Experiment A)
# 
# pca_model <- res$pca   # res — результат Experiment A
# 
# 
# 
# # 6️⃣ Проєкція довгого ряду (Experiment B)
# 
# run_experiment_B <- function(ts, pca_model, w, step) {
#   
#   X <- build_feature_matrix(ts, w, step)
#   
#   X_scaled <- scale(
#     X,
#     center = pca_model$center,
#     scale = FALSE
#   )
#   
#   Z <- predict(pca_model, X_scaled)[, 1:2]
#   
#   list(
#     Z = Z,
#     n_windows = nrow(Z),
#     w = w,
#     step = step
#   )
# }
# 
# 
# # 7️⃣ Запуск: перекриття vs без перекриття
# 
# # Параметри
# w <- 10
# 
# res_overlap <- run_experiment_B(
#   ts_long,
#   pca_model,
#   w = w,
#   step = 1          # повне перекриття
# )
# 
# res_no_overlap <- run_experiment_B(
#   ts_long,
#   pca_model,
#   w = w,
#   step = w          # без перекриття
# )
# 
# res_overlap$n_windows
# res_no_overlap$n_windows
# 
# 
# # 8️⃣ Візуалізація: перекриття vs без перекриття (одне полотно)
# 
# 
# par(mfrow = c(1, 2))
# 
# plot(
#   res_overlap$Z[,1], res_overlap$Z[,2],
#   type = "o",
#   pch = 19,
#   cex = 0.6,
#   xlab = "Z1",
#   ylab = "Z2",
#   main = paste("Overlapping windows\nw =", w, ", step = 1")
# )
# abline(h = 0, v = 0, lty = 2, col = "gray")
# 
# plot(
#   res_no_overlap$Z[,1], res_no_overlap$Z[,2],
#   type = "o",
#   pch = 19,
#   cex = 0.6,
#   xlab = "Z1",
#   ylab = "Z2",
#   main = paste("Non-overlapping windows\nw =", w, ", step =", w)
# )
# abline(h = 0, v = 0, lty = 2, col = "gray")
# 
# par(mfrow = c(1,1))



# ІІ модифікований варіант Експерименту В ---------------------------------

# 🔹 1. Підготовка даних

library(purrr)

# Імпорт колекції часових рядів
import_collection <- function(path) {
  files <- list.files(path, pattern = "\\.txt$", full.names = TRUE)
  files %>%
    map(~ scan(.x, quiet = TRUE)) %>%
    keep(~ length(.) > 0)
}

ts_list <- import_collection("../data")

# Довжини рядів
ts_lengths <- map_int(ts_list, length)
summary(ts_lengths)

# Найдовший ряд
idx_longest <- which.max(ts_lengths)
ts_long <- ts_list[[idx_longest]]
n_long <- length(ts_long)


# 🔹 2. Віконна агрегація з параметром зсуву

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


# 🔹 3. Проєкція у PCA-простір (навчений у Experiment A)


project_to_pca <- function(X, pca_model) {
  Xc <- scale(X,
              center = pca_model$center,
              scale = FALSE)
  Xc %*% pca_model$rotation[, 1:2]
}


# 🔹 4. Побудова композитного рисунка

# par(mfrow = c(3, 1), mar = c(4, 4, 2, 1))
# 
# # (a) Сам часовий ряд
# plot(ts_long, type = "l",
#      main = "(a) Sentiment time series op(t)",
#      xlab = "Time index",
#      ylab = "Sentiment score")
# 
# # (b) Перекривні вікна
# X_overlap <- build_windows(ts_long, w = 10, shift = 1)
# Z_overlap <- project_to_pca(X_overlap, res$pca)
# 
# plot(Z_overlap[,1], Z_overlap[,2], type = "l",
#      main = "(b) PCA trajectory, w = 10, shift = 1",
#      xlab = "Z1", ylab = "Z2")
# abline(h = 0, v = 0, lty = 2, col = "gray")
# 
# # (c) Без перекриття
# X_no <- build_windows(ts_long, w = 10, shift = 10)
# Z_no <- project_to_pca(X_no, res$pca)
# 
# plot(Z_no[,1], Z_no[,2], type = "o",
#      main = "(c) PCA trajectory, w = 10, shift = 10",
#      xlab = "Z1", ylab = "Z2")
# abline(h = 0, v = 0, lty = 2, col = "gray")

layout(
  matrix(
    c(1, 1,
      2, 3),
    nrow = 2,
    byrow = TRUE
  ),
  heights = c(1.2, 1)
)

par(mar = c(4, 4, 2.5, 1))

# (a) Часовий ряд
plot(
  ts_long,
  type = "l",
  main = "(a) Sentiment time series op(t)",
  xlab = "Time index",
  ylab = "Sentiment score"
)

# -------------------------
# (b) PCA — перекривні вікна
# -------------------------
plot(
  Z_overlap[, 1], Z_overlap[, 2],
  type = "n",
  main = "(b) PCA trajectory (w = 10, shift = 1)",
  xlab = expression(Z[1]),
  ylab = expression(Z[2])
)

# ламана
lines(
  Z_overlap[, 1], Z_overlap[, 2],
  lty = 2
)

# точки
points(
  Z_overlap[, 1], Z_overlap[, 2],
  pch = 16,
  cex = 0.4
)

abline(h = 0, v = 0, lty = 2, col = "gray")

# -------------------------
# (c) PCA — без перекриття
# -------------------------
plot(
  Z_no[, 1], Z_no[, 2],
  type = "n",
  main = "(c) PCA trajectory (w = 10, shift = 10)",
  xlab = expression(Z[1]),
  ylab = expression(Z[2])
)

# ламана
lines(
  Z_no[, 1], Z_no[, 2],
  lty = 2
)

# точки
points(
  Z_no[, 1], Z_no[, 2],
  pch = 16,
  cex = 0.7
)

# нумерація точок
text(
  Z_no[, 1], Z_no[, 2],
  labels = seq_len(nrow(Z_no)),
  pos = 3,
  cex = 0.7
)

abline(h = 0, v = 0, lty = 2, col = "gray")

layout(1)



# Обчислюємо метрики ------------------------------------------------------


source("06_dynamic_metrics.R")


metrics_overlap <- trajectory_metrics(Z_overlap)
metrics_no_overlap <- trajectory_metrics(Z_no)

metrics_overlap$length
metrics_no_overlap$length

metrics_overlap$mean_speed
metrics_no_overlap$mean_speed


metrics_overlap$mean_speed
metrics_no_overlap$mean_speed

length(metrics_overlap$angles)
length(metrics_no_overlap$angles)

range(metrics_overlap$angles, na.rm = TRUE)
range(metrics_no_overlap$angles, na.rm = TRUE)






# --- Sanity checks for dynamic metrics ----------------------------------

stopifnot(metrics_overlap$length > 0)
stopifnot(metrics_no_overlap$length > 0)

stopifnot(!is.nan(metrics_overlap$mean_speed))
stopifnot(!is.nan(metrics_no_overlap$mean_speed))

stopifnot(
  length(metrics_overlap$angles) == nrow(Z_overlap) - 2,
  length(metrics_no_overlap$angles) == nrow(Z_no) - 2
)

stopifnot(
  all(metrics_overlap$angles[!is.na(metrics_overlap$angles)] >= 0 &
        metrics_overlap$angles[!is.na(metrics_overlap$angles)] <= pi)
)







