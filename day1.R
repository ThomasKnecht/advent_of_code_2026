# https://adventofcode.com/2026/day/1

data <- readLines("puzzle_data/day1.txt")

ids <- data.frame(
  ids = data
) |>
  dplyr::count(ids) |>
  dplyr::arrange(desc(n))

max_3 <- ids |>
  head(3) |>
  dplyr::mutate(
    ids = as.numeric(ids)
  )

result_1 <- prod(max_3$ids)

min_3 <- ids |>
  tail(3) |>
  dplyr::mutate(
    ids = as.numeric(ids)
  )

result_2 <- prod(min_3$ids)
