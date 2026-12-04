input <- readLines("2015/13-input")

library(dplyr)
library(stringr)

from <- str_extract(input, "\\w*")
to <- str_extract(input, "\\w*\\.$")
to <- str_remove(to, "\\.")
happiness_value <- as.numeric(str_extract(input, "[0-9]+"))
negative <- str_detect(input, "lose")
happiness <- happiness_value * ifelse(negative, -1, 1)

all_names <- c("me", unique(c(from, to)))
n_names <- length(all_names)

mat <- matrix(nrow = n_names, ncol = n_names)
rownames(mat) <- all_names
colnames(mat) <- all_names

for (i in seq_along(from)) {
  from_index <- match(from[i], all_names)
  to_index <- match(to[i], all_names)
  mat[from_index, to_index] <- happiness[i]
}
mat[1, ] <- 0
mat[, 1] <- 0

all_perms <- combinat::permn(all_names, m = n_names)

table_happiness <- function(x) {
  seq_x <- seq_along(x)
  len_x <- length(x)

  tmp <- cbind(
    from = c(x, x),
    to = c(x[c(seq_x[-1], 1)], x[c(len_x, seq_x[-len_x])])
  )

  sum(mat[tmp])
}

perm_values <- vapply(all_perms, table_happiness, numeric(1))
max(perm_values)
