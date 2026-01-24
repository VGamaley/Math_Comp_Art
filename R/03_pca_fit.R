# 03_pca_fit.R
fit_pca <- function(X_train) {
  prcomp(X_train, center = TRUE, scale. = FALSE)
}
