#' Probability Density Function (PDF) of Beta Distribution
#'
#' @param x Vector of quantiles (0 ≤ x ≤ 1)
#' @param alpha Shape parameter α > 0
#' @param beta Shape parameter β > 0
#' @return Density values
#' @export
dbeta_scratch <- function(x, alpha, beta) {
  # Validasi input
  if (alpha <= 0 || beta <= 0) stop("Alpha and beta must be positive")
  if (any(x < 0 | x > 1)) stop("x must be in [0,1]")

  # Hitung konstanta normalisasi
  beta_constant <- gamma(alpha) * gamma(beta) / gamma(alpha + beta)

  # Hitung PDF
  pdf <- (x^(alpha - 1) * (1 - x)^(beta - 1)) / beta_constant

  # Handle kasus boundary
  pdf[x == 0] <- ifelse(alpha == 1, 1/beta_constant, ifelse(alpha < 1, Inf, 0))
  pdf[x == 1] <- ifelse(beta == 1, 1/beta_constant, ifelse(beta < 1, Inf, 0))

  return(pdf)
}

#' Cumulative Distribution Function (CDF) of Beta Distribution
#'
#' @param q Vector of quantiles (0 ≤ q ≤ 1)
#' @param alpha Shape parameter α > 0
#' @param beta Shape parameter β > 0
#' @return Cumulative probabilities
#' @export
pbeta_scratch <- function(q, alpha, beta) {
  # Validasi input
  if (alpha <= 0 || beta <= 0) stop("Alpha and beta must be positive")

  # Fungsi integrand PDF Beta
  beta_pdf <- function(x) {
    (x^(alpha - 1) * (1 - x)^(beta - 1)) / beta(alpha, beta)
  }

  # Hitung CDF sebagai integral dari PDF
  sapply(q, function(val) {
    if (val <= 0) {
      0
    } else if (val >= 1) {
      1
    } else {
      integrate(beta_pdf, lower = 0, upper = val)$value
    }
  })
}

# Fungsi Beta dari Gamma
beta <- function(a, b) {
  gamma(a) * gamma(b) / gamma(a + b)
}
