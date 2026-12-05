source("bike_functions.R")
source("placement_functions.R")
source("evaluation_functions.R")


rates_test <- data.frame(
  origin = c("A", "A", "A", "B"),
  destination = c("B", "C", "D", "A"),
  hour = c(10, 10, 10, 10),
  rate = c(0.5, NA, 1.0, 2.0)
)

fixed <- handle_missing_rates(rates_test)

stopifnot(fixed$rate[2] == 0.75)
stopifnot(!anyNA(fixed$rate))
stopifnot(fixed$was_imputed[2])


even <- create_even_placement(c("A", "B", "C", "D", "E"), 100)

stopifnot(sum(even$bikes) == 100)
stopifnot(max(even$bikes) - min(even$bikes) <= 1)


demand_rates <- data.frame(
  origin = c("A", "A", "B", "B", "C", "D"),
  destination = c("B", "C", "A", "C", "A", "A"),
  hour = c(9, 10, 9, 10, 9, 9),
  rate = c(10, 10, 5, 5, 2, 1)
)

demand <- create_demand_placement(demand_rates, 100)

stopifnot(sum(demand$bikes) == 100)
stopifnot(all(demand$bikes >= 0))
stopifnot(
  demand$bikes[demand$station == "A"] >
    demand$bikes[demand$station == "D"]
)

placement <- data.frame(
  station = c("A", "B", "C"),
  bikes = c(1, 0, 1)
)

requests <- data.frame(
  origin = c("A", "A", "C"),
  destination = c("B", "C", "B"),
  arrival_time = as.POSIXct(
    c(
      "2022-02-23 09:00:00",
      "2022-02-23 09:05:00",
      "2022-02-23 09:10:00"
    )
  )
)

result <- evaluate_placement(requests, placement)

stopifnot(result$served == 2)
stopifnot(result$unserved == 1)
stopifnot(result$total_requests == 3)
stopifnot(sum(result$final_inventory$bikes) == 2)
stopifnot(all(result$final_inventory$bikes >= 0))


final <- result$final_inventory
stopifnot(final$bikes[final$station == "A"] == 0)
stopifnot(final$bikes[final$station == "B"] == 2)
stopifnot(final$bikes[final$station == "C"] == 0)


same_request <- data.frame(
  origin = "A",
  destination = "A",
  arrival_time = as.POSIXct(
    "2022-02-23 09:00:00"
  )
)

same_result <- evaluate_placement(same_request, placement)

stopifnot(same_result$served == 1)
stopifnot(
  same_result$final_inventory$bikes[
    same_result$final_inventory$station == "A"
  ] == 1
)

cat("All placement and evaluation tests passed.\n")
