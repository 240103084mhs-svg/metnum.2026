f <- function(x) {
  x^3 - x - 2
}

f(1)

f(2)
curve(
  f(x), from = 0, to = 2,
  xlab = "x", ylab = "f(x)",
  main = "f(x) = x^3 - x - 2"
)
abline(h = 0, lty = 2)
biseksi <- function(f, a, b, tol = 1e-6, max_iter = 100) {
  
  if (f(a) * f(b) > 0) {
    stop("Tidak ada perubahan tanda pada interval [a,b].")
  }
  
  hasil <- data.frame(
    iterasi = integer(),
    a = numeric(),
    b = numeric(),
    c = numeric(),
    f_c = numeric(),
    error = numeric()
  )
  
  for (i in 1:max_iter) {
    
    c <- (a + b) / 2
    fc <- f(c)
    error <- abs(b - a)
    
    hasil <- rbind(
      hasil,
      data.frame(
        iterasi = i,
        a = a,
        b = b,
        c = c,
        f_c = fc,
        error = error
      )
    )
    
    if (abs(fc) < tol || error < tol) {
      break
    }
    
    if (f(a) * fc < 0) {
      b <- c
    } else {
      a <- c
    }
  }
  
  list(
    akar = c,
    iterasi = i,
    tabel = hasil
  )
}
hasil_biseksi <- biseksi(
  f = f,
  a = 1,
  b = 2,
  tol = 1e-6
)

hasil_biseksi$akar
