# ------------------------ Tes Fungsi Gamma ------------------------
library(Packgamabeta)
## ----data------------------------------------------------------------------
# Data volume kendaraan per jam
sabtu <- c(1435, 1939, 2333)
minggu <- c(2491, 1993, 2778)
## ----estimasi-parameter-sabtu----------------------------------------------
# Estimasi parameter Gamma hari Sabtu dengan MLE
params_sabtu <- gamma_mle_natural(sabtu)

cat("Estimasi Parameter Gamma - Hari Sabtu:\n")
cat("Shape (α):", round(params_sabtu$shape, 4), "\n")
cat("Rate  (λ):", round(params_sabtu$rate, 4), "\n")
## ----estimasi-parameter-minggu---------------------------------------------
# Estimasi parameter Gamma hari Minggu dengan MLE
params_minggu <- gamma_mle_natural(minggu)

cat("Estimasi Parameter Gamma - Hari Minggu:\n")
cat("Shape (α):", round(params_minggu$shape, 4), "\n")
cat("Rate  (λ):", round(params_minggu$rate, 4), "\n")
## ----plot-pdf-sabtu--------------------------------------------------------
# Plot PDF Gamma untuk hari Sabtu
x_sabtu <- seq(1000, 3000, length.out = 200)
pdf_sabtu <- dgamma_natural(x_sabtu, shape = params_sabtu$shape, rate = params_sabtu$rate)
plot(x_sabtu, pdf_sabtu, type = "l", col = "blue", lwd = 2,
     main = "Gamma PDF - Volume Kendaraan Hari Sabtu",
     xlab = "Volume Kendaraan per Jam", ylab = "PDF")
## ----plot-pdf-minggu-------------------------------------------------------
# Plot PDF Gamma untuk hari Minggu
x_minggu <- seq(1000, 3500, length.out = 200)
pdf_minggu <- dgamma_natural(x_minggu, shape = params_minggu$shape, rate = params_minggu$rate)

plot(x_minggu, pdf_minggu, type = "l", col = "darkgreen", lwd = 2,
     main = "Gamma PDF - Volume Kendaraan Hari Minggu",
     xlab = "Volume Kendaraan per Jam", ylab = "PDF")
## ----cdf-2000--------------------------------------------------------------
# Probabilitas volume kendaraan ≤ 2000 (CDF)
cdf_sabtu <- pgamma_natural(2000, params_sabtu$shape, params_sabtu$rate)
cdf_minggu <- pgamma_natural(2000, params_minggu$shape, params_minggu$rate)

cat("Probabilitas volume Sabtu ≤ 2000:", round(cdf_sabtu, 4), "\n")
cat("Probabilitas volume Minggu ≤ 2000:", round(cdf_minggu, 4), "\n")
## ----simulasi-montecarlo---------------------------------------------------
# Simulasi data dengan Gamma Monte Carlo (Sabtu)
set.seed(42)
simul_sabtu <- gamma_montecarlo(100, params_sabtu$shape, params_sabtu$rate)

hist(simul_sabtu, breaks = 15, col = "skyblue",
     main = "Simulasi Monte Carlo - Gamma Sabtu",
     xlab = "Volume Kendaraan per Jam")
###BETA
library(Packgamabeta)
data_awal <- c(0.41, 0.58, 0.75, 0.85, 1.00, 1.08, 1.17, 1.25, 1.35)

mle_result <- beta_mle(data_awal)
alpha_hat <- mle_result$alpha
beta_hat <- mle_result$beta
alpha_hat; beta_hat
pbeta_scratch(0.5, alpha_hat, beta_hat)
pbeta_scratch(0.3, alpha_hat, beta_hat)
set.seed(123)
simulasi <- beta_montecarlo(1000, alpha_hat, beta_hat)

# Histogram
hist(simulasi, breaks = 20, col = "lightblue",
     main = "Simulasi Waktu Rusak (Beta)", xlab = "Nilai Normalisasi")

# Proporsi kerusakan lambat (x > 0.7)
mean(simulasi > 0.7)


# Data awal
data_awal <- c(0.41, 0.58, 0.75, 0.85, 1.00, 1.08, 1.17, 1.25)

# Normalisasi ke [0,1], dengan sedikit perbaikan agar tidak mencapai nilai 0 atau 1
x_min <- min(data_awal)
x_max <- max(data_awal)
epsilon <- 1e-6  # Menambahkan epsilon agar tidak mencapai nilai 0 dan 1

# Hindari nilai 0 dan 1 dalam data normalisasi
data_beta <- (data_awal - x_min + epsilon) / (x_max - x_min + 2 * epsilon)  # Tambahkan epsilon ekstra di pembagi

# Pastikan data berada dalam rentang (0,1)
print(range(data_beta))  # Verifikasi rentang data

# Cek hasil normalisasi
data_beta

# Panggil fungsi MLE
beta_mle(data_beta)

