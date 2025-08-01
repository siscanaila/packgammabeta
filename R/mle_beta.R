#' Maximum Likelihood Estimation for Beta Distribution
#'
#' @param data Vector of observations (0 < data < 1)
#' @return List containing alpha and beta estimates
#' @export
beta_mle <- function(data) {
  if (any(data <= 0) || any(data >= 1)) stop("Data must be in (0,1)")

  # Fungsi likelihood
  likelihood <- function(params) {
    a <- params[1]
    b <- params[2]

    # Hitung produk likelihood
    prod(
      (data^(a - 1) * (1 - data)^(b - 1)) / beta(a, b)
    )
  }

  # Estimasi awal menggunakan metode momen
  m <- mean(data)
  v <- var(data)
  start_alpha <- m * (m * (1 - m) / v - 1)
  start_beta <- (1 - m) * (m * (1 - m) / v - 1)

  # Optimisasi
  result <- optim(
    par = c(start_alpha, start_beta),
    fn = function(params) -likelihood(params),
    method = "L-BFGS-B",
    lower = c(1e-6, 1e-6),
    upper = c(Inf, Inf)
  )

  if (result$convergence != 0) warning("Optimization did not converge")

  return(list(
    alpha = result$par[1],
    beta = result$par[2],
    likelihood = likelihood(result$par),
    convergence = result$convergence
  ))
}
