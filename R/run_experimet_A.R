library(purrr)
library(rio)

# Імпорт колекції часових рядів
import_collection <- function(path) {
  files <- list.files(path, pattern = "\\.txt$", full.names = TRUE)
  
  ts_list <- files %>%
    map(~ scan(.x, quiet = TRUE)) %>%
    keep(~ length(.) > 0)
  
  return(ts_list)
}


# Ключовий момент
# 
# один .txt → один часовий ряд
# 
# жодних змін у логіці старого імпорту

# Обчислення агрегатів (X₁–X₆)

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

# 1-в-1 відповідає формулам (23)–(28)
# ➡️ Назви X₁–X₆ тримаємо на рівні тексту статті


# Формування навчальної вибірки
# 
# Для експерименту A беремо ОДНЕ вікно з кожного ряду
# (це принципово — і це відповідає старій статті).

build_training_set <- function(ts_list, w) {
  
  X <- map(ts_list, function(ts) {
    if (length(ts) < w) return(NULL)
    compute_features(ts[1:w])
  }) %>%
    compact()
  
  if (length(X) == 0) {
    stop("No time series long enough for window w = ", w)
  }
  
  X <- do.call(rbind, X)
  X <- as.matrix(X)
  
  colnames(X) <- paste0("X", 1:6)
  return(as.data.frame(X))
  
}



# Тут важливо:
#   
#   один ряд → один вектор X
# 
# без перекриття вікон
# 
# без динаміки (це буде в experiment_B)


# Реалізація run_experiment_A

run_experiment_A <- function(data_path, w = 10) {
  
  ts_list <- import_collection(data_path)
  
  X_train <- build_training_set(ts_list, w)
  
  X_scaled <- scale(X_train, center = TRUE, scale = FALSE)
  
  pca_model <- prcomp(X_scaled)
  
  Z <- pca_model$x[, 1:2]
  

# Вставка щодо повороту осей ----------------------------------------------

  fix_pca_signs <- function(pca, X_train,
                            axis_for_mean = 2, mean_col = "X1",
                            axis_for_var  = 1,  var_col  = "X3") {
    Z <- pca$x[, 1:2, drop = FALSE]
    
    # 1) орієнтація осі, що відповідає "рівню сентименту"
    if (cor(Z[, axis_for_mean], X_train[[mean_col]]) < 0) {
      pca$rotation[, axis_for_mean] <- -pca$rotation[, axis_for_mean]
      pca$x[, axis_for_mean] <- -pca$x[, axis_for_mean]
      Z[, axis_for_mean] <- -Z[, axis_for_mean]
    }
    
    # 2) орієнтація осі, що відповідає "варіативності/напруженості"
    if (cor(Z[, axis_for_var], X_train[[var_col]]) < 0) {
      pca$rotation[, axis_for_var] <- -pca$rotation[, axis_for_var]
      pca$x[, axis_for_var] <- -pca$x[, axis_for_var]
      Z[, axis_for_var] <- -Z[, axis_for_var]
    }
    
    list(pca = pca, Z = Z)
  }
  
  # застосування:
  tmp <- fix_pca_signs(res$pca, res$X, axis_for_mean = 2, mean_col = "X1",
                       axis_for_var = 1, var_col = "X3")
  
  res$pca <- tmp$pca
  res$Z   <- tmp$Z
  rm(tmp)
  
  
# Кінець вставки ----------------------------------------------------------

  
  
  
  
  list(
    X = X_train,
    pca = pca_model,
    Z = Z,
    explained_variance = summary(pca_model)$importance[2, 1:2]
  )
}

res <- run_experiment_A("../data", w = 10)


nrow(res$X)
res$explained_variance

# # Мінімальний, але коректний scatter plot (base R)
# 
# plot_Z12 <- function(Z) {
#   
#   plot(
#     Z[, 1], Z[, 2],
#     xlab = expression(Z[1]),
#     ylab = expression(Z[2]),
#     main = "Projection of sentiment windows onto the first two principal components",
#     pch = 19,
#     cex = 0.6
#   )
#   
#   abline(h = 0, v = 0, lty = 2, col = "gray")
# }
# 
# # Виклик
# plot_Z12(res$Z)


# Варіант, ближчий до публікаційного
# 
# Додаємо пояснену дисперсію в підписи осей — це дуже добре виглядає в статті.

plot_Z12 <- function(Z, explained_variance) {
  
  xlab_txt <- paste0(
    "Z1 (", round(explained_variance[1] * 100, 1), "%)"
  )
  
  ylab_txt <- paste0(
    "Z2 (", round(explained_variance[2] * 100, 1), "%)"
  )
  
  plot(
    Z[, 1], Z[, 2],
    xlab = xlab_txt,
    ylab = ylab_txt,
    main = "Sentiment time series windows in the space of principal components",
    pch = 19,
    cex = 0.6
  )
  
  abline(h = 0, v = 0, lty = 2, col = "gray")
}

# Виклик
plot_Z12(res$Z, res$explained_variance)




# Мінімальний код: знайти найдовший ряд -----------------------------------

# Довжини всіх часових рядів
ts_lengths <- map_int(ts_list, length)

summary(ts_lengths)







