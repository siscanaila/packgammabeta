#' Beta Random Number Generation
#'
#' @param n jumlah sampel
#' @param alpha parameter shape α
#' @param beta parameter shape β
#' @return sampel acak
#' @export
rbeta_scratch <- function(n, alpha, beta) {
  # Menggunakan metode transformasi dari Gamma
  g1 <- sapply(1:n, function(x) sum(-log(runif(alpha))))
  g2 <- sapply(1:n, function(x) sum(-log(runif(beta))))

  g1 / (g1 + g2)
}
