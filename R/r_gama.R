rgamma_full <- function(n, shape, rate = 1) {
  if (shape <= 0 || rate <= 0) stop("Parameters must be positive")

  if (shape < 1) {
    # Gunakan metode Johnk's
    x <- numeric(n)
    for (i in 1:n) {
      repeat {
        u <- runif(1)
        v <- runif(1)
        w <- u^(1/shape) * v^(1/(1-shape))

        if (w <= 1) {
          e <- rexp(1)
          x[i] <- w * e / rate
          break
        }
      }
    }
    return(x)
  } else {
    return(rgamma_marsaglia(n, shape, rate))
  }
}
