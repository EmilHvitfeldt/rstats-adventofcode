input <- readLines("2026/02-input")
input <- input |> strsplit("") |> unlist()

tab <- input |>
  table()

path <- c("r", "o", "y", "g", "b", "v")
tab["r"] *
  6 +
  5 +
  (tab["v"] - 1) * 6 +
  #5 + (tab["b"]-1) * 6 +
  # I didn't have any b
  4 +
  (tab["g"] - 1) * 6 +
  5 +
  (tab["y"] - 1) * 6 +
  5 +
  (tab["o"] - 1) * 6
