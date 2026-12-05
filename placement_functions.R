# placement_functions.R
# Functions for handling missing rates and creating initial bike placements.
# Run from the project root directory.

#' Estimate missing hourly arrival rates
#'
#' @param rates Data frame returned by estimate_arrival_rates(), containing
#'   origin, destination, hour, and rate.
#' @return The input data frame with missing rate values filled and a
#'   was_na logical column.

handle_missing_rates <- function(rates) {
  names <- c("origin", "destination", "hour", "rate")
  if (!all(names %in% names(rates))) {
    stop("rates must contain: ", paste(required, collapse = ", "))
  }

  rates$origin <- as.character(rates$origin)
  rates$destination <- as.character(rates$destination)

  if (any(rates$rate < 0, na.rm = TRUE)) {
    stop("Arrival rates cannot be negative.")
  }

  observed <- rates$rate[!is.na(rates$rate)]
  if (length(observed) == 0) {
    stop("All arrival rates are NA, thus 
         there is no observed rate to impute from.")
  }

  total_mean <- mean(observed)
  rates$was_na <- is.na(rates$rate)

  missing_rows <- which(rates$was_na)

  for (i in missing_rows) {
    same_origin_at_hour <- rates$rate[
      rates$origin == rates$origin[i] &
        rates$hour == rates$hour[i] &
        !is.na(rates$rate)
    ]

    if (length(same_origin_at_hour) > 0) {
      rates$rate[i] <- mean(same_origin_at_hour)
    } else {
      same_origin <- rates$rate[
        rates$origin == rates$origin[i] &
          !is.na(rates$rate)
      ]

      if (length(same_origin) > 0) {
        rates$rate[i] <- mean(same_origin)
      } else {
        rates$rate[i] <- total_mean
      }
    }
  }

  return(rates)
}


#' Create an approximately even allocation of a fixed fleet
#'
#' @param stations Character vector of station labels.
#' @param fleet_size Nonnegative integer fleet size.
#' @return Data frame with station and bikes columns.
create_even_placement <- function(stations, fleet_size) {
  
  stations <- sort(unique(as.character(stations)))
  stations <- stations[!is.na(stations) & stations != ""]

  if (length(stations) == 0) 
    stop("stations must contain at least one station.")
  if (length(fleet_size) != 1 || is.na(fleet_size) ||
      !is.finite(fleet_size) || fleet_size < 0 ||
      fleet_size != floor(fleet_size)) {
    stop("fleet_size must be a nonnegative integer.")
  }

  num_stations <- length(stations)
  base <- fleet_size %/% num_stations
  remainder <- fleet_size %% num_stations
  bikes <- rep(as.integer(base), num_stations)

  if (remainder > 0) {
    bikes[seq_len(remainder)] <- bikes[seq_len(remainder)] + 1
  }
  
  even_placement <- data.frame(station = stations, bikes = bikes)
  
  return(even_placement)
}


#' Create an allocation proportional to estimated outgoing demand
#'
#' 
#' @param rates Data frame containing origin, destination, hour, and rate.
#' @param fleet_size Nonnegative integer fleet size.
#' @return Data frame with station and bikes columns.
create_demand_placement <- function(rates, fleet_size) {
  names <- c("origin", "destination", "rate")
  
  if (!all(names %in% names(rates))) {
    stop("rates must contain: ", paste(required, collapse = ", "))
  }
  
  if (anyNA(rates$rate) || any(!is.finite(rates$rate)) ||
      any(rates$rate < 0)) {
    stop(" rates must be finite and nonnegative.")
  }
  
  if (length(fleet_size) != 1 || is.na(fleet_size) ||
      !is.finite(fleet_size) || fleet_size < 0 ||
      fleet_size != floor(fleet_size)) {
    stop("fleet_size must be a nonnegative integer.")
  }

  stations <- sort(unique(c(
    as.character(rates$origin),
    as.character(rates$destination)
  )))
  
  stations <- stations[!is.na(stations) & stations != ""]
  if (length(stations) == 0) 
    stop("No stations found in rates.")

  # Sum rates by origin. The rate table is hourly, so this sums across
  # both hours and destinations to obtain each station's outgoing demand score.
  demand_sum <- tapply(rates$rate, as.character(rates$origin), sum)
  demand <- setNames(rep(0, length(stations)), stations)
  demand[names(demand_sum)] <- demand_sum

  if (sum(demand) == 0) {
    return(create_even_placement(stations, fleet_size))
  }

  ideal <- fleet_size * demand / sum(demand)
  bikes <- floor(ideal)
  remaining <- as.integer(fleet_size - sum(bikes))

  if (remaining > 0) {
    order_of_leftover <- order(-(ideal - bikes), stations)
    chosen <- order_of_leftover[seq_len(remaining)]
    bikes[chosen] <- bikes[chosen] + 1
  }

  demand_placement<- data.frame(station = stations, bikes = as.integer(bikes))
  
  return(demand_placement)
}
