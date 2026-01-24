# 02_window_aggregation.R
aggregate_window <- function(ts, w) {
  
  n <- length(ts)
  if (n < w) return(NULL)
  
  idx <- seq(1, n - w + 1, by = 1)
  
  do.call(rbind, lapply(idx, function(i) {
    window <- ts[i:(i + w - 1)]
    data.frame(
      X1 = mean(window),
      X2 = median(window),
      X3 = sd(window),
      X4 = min(window),
      X5 = max(window),
      X6 = max(window) - min(window)
    )
  }))
}
