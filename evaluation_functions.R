#' Evaluate one initial bike placement against a request sequence
#'
#' Requests are processed in chronological order. A served request moves
#' one bike immediately from origin to destination. A same-station request
#' is counted as served if a bike is present, but does not change inventory.
#'
#' @param requests Data frame with origin, destination, arrival_time.
#' @param placement Data frame with station, bikes.
#' @return List with served, unserved, total_requests, and final_inventory.
#' 
#' 
source("Bike_Functions.R")


source("placement_functions.R")



evaluate_placement <- function(requests, placement) {
  request_cols <- c("origin", "destination", "arrival_time")
  placement_cols <- c("station", "bikes")

  if (!all(request_cols %in% names(requests))) {
    stop("requests must contain: ", paste(request_cols, collapse = ", "))
  }
  if (!all(placement_cols %in% names(placement))) {
    stop("placement must contain: ", paste(placement_cols, collapse = ", "))
  }
  if (!inherits(requests$arrival_time, "POSIXct")) {
    stop("requests$arrival_time must be POSIXct.")
  }
  if (anyNA(requests[, request_cols])) 
    stop("Requests contain missing values.")
  if (anyNA(placement$station) || anyDuplicated(placement$station)) {
    stop("Placement station labels must be unique and nonmissing.")
  }
  if (anyNA(placement$bikes) || 
      any(!is.finite(placement$bikes)) ||
      any(placement$bikes < 0) || 
      any(placement$bikes != floor(placement$bikes))) {
    stop("placement$bikes must be nonnegative integers.")
  }

  inventory <- as.integer(placement$bikes)
  names(inventory) <- as.character(placement$station)

  request_stations <- unique(c(
    as.character(requests$origin),
    as.character(requests$destination)
  ))
  if (!all(request_stations %in% names(inventory))) {
    stop("Every request origin and destination must appear in placement.")
  }

  requests <- requests[order(requests$arrival_time), , drop = FALSE]

  served <- 0
  unserved <- 0

  if (nrow(requests) > 0) {
    for (i in seq_len(nrow(requests))) {
      origin <- as.character(requests$origin[i])
      destination <- as.character(requests$destination[i])

      if (inventory[origin] > 0) {
        served <- served + 1
        if (origin != destination) {
          inventory[origin] <- inventory[origin] - 1
          inventory[destination] <- inventory[destination] + 1
        }
      } else {
        unserved <- unserved + 1
      }
    }
  }

  final_inventory <- data.frame(
    station = names(inventory),
    bikes = as.integer(inventory),
    row.names = NULL
  )

  stopifnot(served + unserved == nrow(requests))
  stopifnot(sum(final_inventory$bikes) == sum(placement$bikes))
  stopifnot(all(final_inventory$bikes >= 0))

  result <- list(
    served = served,
    unserved = unserved,
    total_requests = nrow(requests),
    final_inventory = final_inventory
  )
  
  return(result)
}


#' Compare even and demand-based placements over simulated days
#'
#' Calls the existing simulate_arrivals(rates, start_time, end_time) once
#' per day, then evaluates that same request data under both placements.
#'
#' @param rates Completed hourly OD rate table.
#' @param even_placement Even placement data frame.
#' @param demand_placement Demand-based placement data frame.
#' @param start_date First simulation date, coercible to Date.
#' @param n_days Number of simulated days.
#' @return One row per day with total, served, and unserved request counts.
compare_placements <- function(
    rates,
    even_placement,
    demand_placement,
    start_date,
    n_days = 100) {


  if (length(n_days) != 1 || is.na(n_days) ||
      !is.finite(n_days) || n_days < 1 || n_days != floor(n_days)) {
    stop("n_days must be a positive integer.")
  }
  if (sum(even_placement$bikes) != sum(demand_placement$bikes)) {
    stop("Both placements must have the same total fleet size.")
  }
  if (!setequal(even_placement$station, demand_placement$station)) {
    stop("Both placements must contain exactly the same stations.")
  }

  start_date <- as.Date(start_date)
  if (is.na(start_date)) 
    stop("start_date could not be converted to Date.")

  results <- data.frame(
    day = as.Date(rep(NA, n_days)),
    total_requests = integer(n_days),
    even_served = integer(n_days),
    even_unserved = integer(n_days),
    demand_served = integer(n_days),
    demand_unserved = integer(n_days)
  )

  for (d in seq_len(n_days)) {
    current_date <- start_date + (d - 1)
    next_date <- current_date + 1

    day_start <- as.POSIXct(
      paste(current_date, "00:00:00"),
      format = "%Y-%m-%d %H:%M:%S"
    )
    day_end <- as.POSIXct(
      paste(next_date, "00:00:00"),
      format = "%Y-%m-%d %H:%M:%S"
    )

    requests <- simulate_arrivals(rates, day_start, day_end)

    even_result <- evaluate_placement(requests, even_placement)
    demand_result <- evaluate_placement(requests, demand_placement)

    results[d, ] <- list(
      current_date,
      nrow(requests),
      even_result$served,
      even_result$unserved,
      demand_result$served,
      demand_result$unserved
    )
  }

  return(results)
}
