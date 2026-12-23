true_value <- exp(x)

error <- abs(true_value - approximation)

data.frame(
  n = n,
  approximation = approximation,
  error = error
)
plot(
  n,
  error,
  type = "b",
  log = "y",
  xlab = "Orde polinom",
  ylab = "Galat absolut",
  main = "Konvergensi Deret Maclaurin untuk exp(x)"
)