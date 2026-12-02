input <- readLines("2018/01-input")

input <- as.integer(input)
input_len <- length(input)

res <- new.env()

total <- 0

i <- 0
repeat {
  total <- total + input[i %% input_len + 1]
  key <- as.character(total)
  if (!is.null(res[[key]])) {
    break
  }

  res[[key]] <- 1
  i <- i + 1
}
total
