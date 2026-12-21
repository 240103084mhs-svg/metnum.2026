# ======================================================
# UAS METODE NUMERIK - D5 UTBK 2019 - BISECTION
# Berapa skor aman masuk Pendidikan Matematika UPI?
# ======================================================

rm(list = ls())

# 1. Data dari PPT Slide 7
# Sigma T = 70679.125, Sigma T^2 = 38168043.734, N = 132
mu <- 535.4479
sigma <- 49.6594
q <- 41 / 132  # 0.3106

# 2. Fungsi Phi ditulis SENDIRI pakai deret Marsaglia / erf
# Ini pengganti pnorm, biar sesuai klaim di PPT "inti ditulis sendiri"
Phi <- function(z) {
  # Phi(z) = 0.5 * (1 + erf(z / sqrt(2)))
  # erf(x) pakai deret Taylor
  x <- z / sqrt(2)
  # deret: erf(x) = 2/sqrt(pi) * sum (-1)^n * x^(2n+1) / (n! * (2n+1))
  term <- x
  total <- x
  n <- 0
  repeat {
    n <- n + 1
    term <- term * (-x^2) / n
    add <- term / (2*n + 1)
    total <- total + add
    if (abs(add) < 1e-15) break
    if (n > 100) break
  }
  erf_x <- 2 / sqrt(pi) * total
  return(0.5 * (1 + erf_x))
}

# Cek Phi sendiri vs pnorm (harus selisih <= 1e-15, sesuai PPT Slide 8)
cat("Cek Phi(0.29304) =", Phi(0.29304), " | pnorm =", pnorm(0.29304), "\n")

# 3. Fungsi yang dicari akarnya
f <- function(s) 1 - Phi((s - mu) / sigma) - q

# 4. Fungsi Bisection (dari PPT Slide 8, tidak diubah)
bisection <- function(f, a, b, tol = 1e-4, maxit = 100) {
  fa <- f(a); fb <- f(b)
  if (fa * fb > 0) return(list(ok = FALSE))  # tdk terkurung
  for (n in 1:maxit) {
    c  <- (a + b) / 2          # titik tengah
    fc <- f(c)
    if (fc == 0 || (b - a)/2 < tol) break  # berhenti
    if (fa * fc < 0) { b <- c; fb <- fc }
    else             { a <- c; fa <- fc }
  }
  list(ok = TRUE, root = c, iter = n)
}

# 5. Jalankan
hasil <- bisection(f, 400, 700, 1e-4)
print(hasil)

# 6. Pembanding (cek kewajaran, sesuai PPT Slide 8)
cat("\nPembanding qnorm =", qnorm(1 - q, mean = mu, sd = sigma), "\n")
cat("Pembanding uniroot =", uniroot(f, c(400, 700))$root, "\n")
cat("Akar bisection =", hasil$root, "\n")
cat("Iterasi =", hasil$iter, " (harus 22)\n")
