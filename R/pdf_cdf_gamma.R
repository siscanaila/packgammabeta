#' Probability Density Function (PDF) of Gamma Distribution (Non-Log)
#'
#' @param x Vector of quantiles
#' @param shape Shape parameter (alpha)
#' @param rate Rate parameter (beta)
#' @return Density values (non-log)
#' @export
dgamma_natural <- function(x, shape, rate = 1) {
  # Validasi input
  if (shape <= 0 || rate <= 0) {
    stop("Shape and rate parameters must be positive")
  }
  if (any(x < 0)) {
    stop("x must be non-negative")
  }

  # Implementasi rumus Gamma PDF langsung:
  # f(x) = (β^α * x^(α-1) * e^(-βx)) / Γ(α)

  # Hitung komponen-komponennya
  numerator <- (rate^shape) * (x^(shape - 1)) * exp(-rate * x)
  denominator <- gamma(shape)  # Menggunakan fungsi gamma bawaan R

  pdf_values <- numerator / denominator

  # Handle kasus khusus saat x = 0
  pdf_values[x == 0] <- ifelse(shape == 1, rate, 0)

  return(pdf_values)
}

#' Cumulative Distribution Function (CDF) of Gamma Distribution
#'
#' @param q Vector of quantiles
#' @param shape Shape parameter (alpha)
#' @param rate Rate parameter (beta)
#' @return Cumulative probabilities
#' @export
pgamma_natural <- function(q, shape, rate = 1) {
  # Validasi input
  if (shape <= 0 || rate <= 0) {
    stop("Shape and rate parameters must be positive")
  }

  # Fungsi integrand untuk PDF Gamma
  gamma_pdf <- function(x) {
    (rate^shape) * (x^(shape - 1)) * exp(-rate * x) / gamma(shape)
  }

  # Hitung CDF sebagai integral dari PDF
  sapply(q, function(val) {
    if (val <= 0) {
      return(0)
    } else {
      integrate(gamma_pdf, lower = 0, upper = val)$value
    }
  })
}
