input <- readLines("2026/02-input")
input <- input |> strsplit("") |> unlist()

path <- c("r", "o", "y", "g", "b", "v")

current <- "r"

distance <- 0

for (i in input) {
  cur_index <- match(current, path)
  i_index <- match(i, path)

  if (cur_index == i_index) {
    distance <- distance + 6
  }
  if (cur_index < i_index) {
    distance <- distance + (i_index - cur_index)
    current <- path[i_index]
  }
  if (cur_index > i_index) {
    distance <- distance + (6 - cur_index + i_index)
    current <- path[i_index]
  }
}

distance
