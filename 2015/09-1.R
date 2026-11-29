input <- readLines("2015/09-input")

library(dplyr)
library(tidyr)

input_tbl <- tibble(input) %>%
  separate(input, c("destinations", "distance"), " = ", convert = TRUE) %>%
  separate(destinations, c("to", "from"), " to ")

city_names <- unique(c(input_tbl$from, input_tbl$to))

n_cities <- length(city_names)
dist_mat <- matrix(ncol = n_cities, nrow = n_cities)
colnames(dist_mat) <- city_names
rownames(dist_mat) <- city_names

for (row in seq_len(nrow(input_tbl))) {
  dat <- input_tbl[row, ]
  dist_mat[
    match(dat$from, city_names),
    match(dat$to, city_names)
  ] <- dat$distance
  dist_mat[
    match(dat$to, city_names),
    match(dat$from, city_names)
  ] <- dat$distance
}

all_paths <- input_tbl %>%
  select(-distance) %>%
  unlist() %>%
  unique() %>%
  combinat::permn() |>
  lapply(match, city_names)

calc_distance <- function(x) {
  sum(dist_mat[cbind(x[-length(x)], x[-1])])
}

purrr::map_int(all_paths, calc_distance) %>%
  min()
