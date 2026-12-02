library(stringr)

input <- readLines("2018/05-input")

voids <- c(paste0(letters, LETTERS), paste0(LETTERS, letters))

void_regex <- paste0("(", paste(voids, collapse = "|"), ")")

reduce_poly <- function(string) {
  old <- string
  repeat {
    new <- str_remove_all(old, void_regex)
    if (new == old) {
      return(new)
    }
    old <- new
  }
}

reduced <- reduce_poly(input)

remove_and_reduce <- function(x) {
  nchar(reduce_poly(str_remove_all(reduced, x)))
}

purrr::map_int(paste0("(", letters, "|", LETTERS, ")"), remove_and_reduce) |>
  min()
