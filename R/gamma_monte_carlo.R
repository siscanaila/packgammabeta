#' Monte Carlo Simulation for Gamma Distribution
#'
#' @param n jumlah sampel
#' @param shape parameter bentuk (α)
#' @param rate parameter laju (β)
#' @return sampel acak dari distribusi Gamma
#' @export
gamma_montecarlo <- function(n, shape, rate) {
  # Inisialisasi sampel acak menggunakan distribusi Gamma
  samples <- numeric(n)

  for (i in 1:n) {
    # Melakukan simulasi untuk menghasilkan sampel Gamma
    u1 <- runif(1)
    u2 <- runif(1)
    samples[i] <- (-log(u1) / rate) * (shape / (shape + 1))
  }

  return(samples)
}
