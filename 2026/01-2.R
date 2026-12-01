library(stringr)
input <- scan("2026/01-input")

input |>
  table() |>
  sort() |>
  head(3) |>
  names() |>
  as.numeric() |>
  prod()
