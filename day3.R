data <- readLines("puzzle_data/day3.txt")

data_number <- purrr::map(data, ~gsub("\\.", "0", .x))
data_number <- purrr::map(data_number, ~gsub("#", "1", .x))


data_splitted <- purrr::map(data_number, ~strsplit(.x, "")[[1]])

data_splitted <- purrr::map(data_splitted, as.numeric)

data_matrix <- matrix(unlist(data_splitted), ncol = 141, byrow = TRUE)

number_rectangles <- 0

for(window_size in 2:141){
  window <- matrix(data = rep(0, window_size*window_size), window_size, window_size)

  window[1,1] <- 1
  window[1, window_size] <- 1
  window[window_size, 1] <- 1
  window[window_size, window_size] <- 1

  end <- 141-window_size

  for(i in 0:end){

    init_x <- 1:window_size
    init_y <- 1:window_size

    for(j in 0:end){
      edges_checked <- window * data_matrix[init_y+j,init_x+i]

      if(sum(edges_checked) == 4){
        number_rectangles = number_rectangles + 1
      }
    }
  }
}



# part 2


number_rectangles <- 0

for(window_size in 2:141){
  print(window_size)

  for(z in 0:(window_size-2)){
    window <- matrix(data = rep(0, window_size*window_size), window_size, window_size)
    #(y, x)
    window[1, 1+z] <- 1
    window[1+z, window_size] <- 1
    window[window_size, window_size-z] <- 1
    window[window_size-z, 1] <- 1

    end <- 141-window_size

    for(i in 0:end){

      init_x <- 1:window_size
      init_y <- 1:window_size

      for(j in 0:end){
        edges_checked <- window * data_matrix[init_y+j,init_x+i]

        if(sum(edges_checked) == 4){
          number_rectangles = number_rectangles + 1
        }
      }
    }
  }
}







