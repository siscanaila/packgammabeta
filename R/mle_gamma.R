#' Maximum Likelihood Estimation for Gamma Distribution
#'
#' @param data Vector of observations
#' @return List containing shape (alpha) and rate (beta) estimates
#' @export
gamma_mle_natural <- function(data) {
  if (any(data <= 0)) {
    stop("Data must be positive for Gamma distribution")
  }

  # Fungsi likelihood (non-log)
  likelihood <- function(params) {
    shape <- params[1]
    rate <- params[2]

    # Hitung produk likelihood
    prod(
      (rate^shape) * (data^(shape - 1)) * exp(-rate * data) / gamma(shape)
    )
  }

  # Estimasi awal menggunakan metode momen
  m <- mean(data)
  v <- var(data)
  start_shape <- m^2 / v
  start_rate <- m / v

  # Optimisasi untuk memaksimalkan likelihood
  result <- optim(
    par = c(start_shape, start_rate),
    fn = function(params) -likelihood(params), # Minimalkan negatif likelihood
    method = "L-BFGS-B",
    lower = c(1e-6, 1e-6),
    upper = c(Inf, Inf)
  )

  if (result$convergence != 0) {
    warning("Optimization did not converge")
  }

  return(list(
    shape = result$par[1],
    rate = result$par[2],
    likelihood = likelihood(result$par),
    convergence = result$convergence
  ))
}
