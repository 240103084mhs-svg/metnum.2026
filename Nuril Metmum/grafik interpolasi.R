x_grid <- seq(
  min(x),
  max(x),
  length.out = 300
)

y_lagrange <- sapply(
  x_grid,
  function(t) lagrange(x, y, t)
)

plot(
  x,
  y,
  pch = 19,
  xlab = "x",
  ylab = "y",
  main = "Perbandingan Interpolasi"
)

lines(
  x_grid,
  y_lagrange,
  lwd = 2
)

points(
  2.5,
  lagrange(x, y, 2.5),
  pch = 19
)