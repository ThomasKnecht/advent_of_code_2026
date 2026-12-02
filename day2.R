waypoints <- unlist(strsplit(readLines("puzzle_data/day2.txt"), ""))
#waypoints <- unlist(strsplit("roygbvroygbvroygbv", ""))
waypoints_start <- c("r", head(waypoints, -1))
waypoints_end <- waypoints


single_distances <- purrr::map2_dbl(waypoints_start, waypoints_end, ~get_distance(..1, ..2))

result_1 <- sum(single_distances)

waypoinds_ids <- purrr::map_dbl(waypoints, get_id)

waypoints_frame <- data.frame(
  waypoint = waypoints,
  id = as.factor(waypoinds_ids)
)



waypoints_arranged <- waypoints[order(match(waypoints, c("r", "v", "b", "g", "y", "o")))]

waypoints_start_2 <- c("r", head(waypoints_arranged, -1))
waypoints_end_2 <- waypoints_arranged


single_distances <- purrr::map2_dbl(waypoints_start_2, waypoints_end_2, ~get_distance(..1, ..2))

result_2 <- sum(single_distances)


get_distance <- function(waypoint_start, waypoint_end){

    pos_start <- get_id(waypoint_start)

    pos_end <- get_id(waypoint_end)


      if(pos_end <= pos_start){
        to_end <- 6-pos_start
        from_start <- pos_end

        out <- sum(c(to_end, from_start), na.rm = TRUE)
      } else {
        out <- pos_end - pos_start
      }


  return(out)
}

get_id <- function(waypoint){
  switch(
    waypoint,
    "r" = 1,
    "o" = 2,
    "y" = 3,
    "g" = 4,
    "b" = 5,
    "v" = 6
  )
}
