#' Monte Carlo Simulation for Beta Distribution
#'
#' @param n jumlah sampel
#' @param alpha parameter bentuk α
#' @param beta parameter bentuk β
#' @return sampel acak dari distribusi Beta
#' @export
beta_montecarlo <- function(n, alpha, beta) {
  # Inisialisasi sampel acak menggunakan distribusi Beta
  samples <- numeric(n)

  for (i in 1:n) {
    # Menghasilkan dua sampel acak dari distribusi Gamma
    gamma1 <- rgamma(1, shape = alpha, rate = 1)
    gamma2 <- rgamma(1, shape = beta, rate = 1)

    # Melakukan simulasi untuk mendapatkan distribusi Beta
    samples[i] <- gamma1 / (gamma1 + gamma2)
  }

  return(samples)
}
