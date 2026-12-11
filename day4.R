test_data <- c(
  "rgbrgbrgbr",
  "?rv",
  "o??v???y",
  "??bg?v??",
  "??b?????",
  "???"
)

barcodes <- readLines("puzzle_data/day4.txt")

puzzle_1 <- sum(purrr::map_int(barcodes, get_instruction_length))

full_barcode <- paste0(barcodes, collapse = "")

puzzle_2 <- sum(purrr::map_int(full_barcode, get_instruction_length))


splitInParts <- function(string, size) {
  pat <- paste0('(?<=.{', size, '})')
  strsplit(string, pat, perl = TRUE)[[1]]
}


fill_in <- function(string_vector, split_length) {
  diff_lenght <- split_length - length(string_vector)

  fill_in <- rep("?", diff_lenght)

  out <- c(string_vector, fill_in)

  return(out)
}

get_instruction_length <- function(string) {
  check <- FALSE
  split_length <- 1

  instruction_length <- NULL

  while (isFALSE(check)) {
    splitted <- splitInParts(string, split_length)

    splitted_reduced <- splitted[grepl("[roygbv]", splitted)]

    if (length(splitted_reduced) == 0) {
      instruction_length <- 1
      check <- TRUE

      break
    }

    test <- strsplit(splitted_reduced, "")

    test_filled <- purrr::map(test, ~ fill_in(.x, split_length))

    output <- matrix(unlist(test_filled), ncol = split_length, byrow = TRUE)

    out_check <- c()

    for (i in 1:split_length) {
      check_same <- output[, i]

      check_same <- check_same[!grepl("\\?", check_same)]

      unique_colors <- unique(check_same)

      out_check <- c(out_check, length(unique_colors) <= 1)
    }

    check <- all(out_check)

    if (check) {
      instruction_length <- split_length
      break
    } else {
      split_length <- split_length + 1
    }
  }

  return(instruction_length)
}
