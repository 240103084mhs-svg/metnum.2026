hasil <- data.frame(
  Metode = c(
    "Linear",
    "Lagrange",
    "Newton"
  ),
  
  Hasil = c(
    approx(x, y, xout = 2.5)$y,
    lagrange(x, y, 2.5),
    newton(x, y, 2.5)
  )
)

print(hasil)