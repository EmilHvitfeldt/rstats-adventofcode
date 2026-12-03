read_matrix <- function(path, sep = "", fill = NA, type = identity) {
  lines <- readLines(path)
  tokens <- strsplit(lines, sep)
  token_lengths <- lengths(tokens)
  res <- matrix(fill, nrow = length(lines), ncol = max(token_lengths))

  for (i in seq_along(lines)) {
    res[i, seq_len(token_lengths[i])] <- type(tokens[[i]])
  }
  res
}

input <- read_matrix("2026/03-input")

input_size <- dim(input)[1]

count <- 0

for (size in 2:input_size) {
  for (x in seq(1, input_size - size + 1)) {
    for (y in seq(1, input_size - size + 1)) {
      for (z in seq(0, size - 2)) {
        if (
          input[x, y + z] == "#" &&
            input[x + z, y + size - 1] == "#" &&
            input[x + size - 1, y + size - 1 - z] == "#" &&
            input[x + size - 1 - z, y] == "#"
        ) {
          count <- count + 1
        }
      }
    }
  }
}
count
