# R/06_dynamics_metrics.R
# -------------------------------------------------------

trajectory_metrics <- function(Z) {
  # Вектори зсуву між послідовними точками
  deltas <- diff(Z)
  
  # Довжини кроків (евклідова метрика)
  step_lengths <- sqrt(rowSums(deltas^2))
  
  # Кутова метрика
  angles <- sapply(
    1:(nrow(deltas) - 1),
    function(k) {
      u <- deltas[k, ]
      v <- deltas[k + 1, ]
      
      nu <- sqrt(sum(u^2))
      nv <- sqrt(sum(v^2))
      
      # Якщо один із сегментів нульовий — кут не визначений
      if (nu == 0 || nv == 0) {
        return(NA_real_)
      }
      
      # Косинус кута + числова стабільність
      cos_theta <- sum(u * v) / (nu * nv)
      cos_theta <- max(min(cos_theta, 1), -1)
      
      acos(cos_theta)
    }
  )
  
  list(
    length = sum(step_lengths),                # L
    mean_speed = mean(step_lengths),           # \bar v
    angles = angles,                           # \theta_k
    mean_angle = mean(angles, na.rm = TRUE)    # \bar \theta
  )
}






