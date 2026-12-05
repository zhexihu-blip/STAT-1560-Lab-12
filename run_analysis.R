library(dplyr)

source("Bike_Functions.R")
source("placement_functions.R")     
source("evaluation_functions.R")    

fleet_size <- 100
n_days <- 100

rate_window_start <- as.POSIXct(
  "2022-02-16 00:00:00"
)
rate_window_end <- as.POSIXct(
  "2022-02-22 00:00:00"
)
simulation_start_date <- "2022-02-23"

bike <- read.csv("sample_bike.csv")

rates <- estimate_arrival_rates(
  bike,
  rate_window_start,
  rate_window_end
)

rates <- handle_missing_rates(rates)

paste("Number of estimated hour rates from NA:",
    sum(rates$was_na), "\n")


stations <- sort(unique(c(
  as.character(rates$origin),
  as.character(rates$destination)
)))

even_placement <- create_even_placement(stations, fleet_size)
demand_placement <- create_demand_placement(rates, fleet_size)

stopifnot(sum(even_placement$bikes) == fleet_size)
stopifnot(sum(demand_placement$bikes) == fleet_size)

dir.create("results", showWarnings = FALSE, recursive = TRUE)

write.csv(even_placement, "even_placement.csv", row.names = FALSE)
write.csv(demand_placement, "demand_placement.csv", row.names = FALSE)

set.seed(1)

simulation_results <- compare_placements(
  rates = rates,
  even_placement = even_placement,
  demand_placement = demand_placement,
  start_date = simulation_start_date,
  n_days = n_days
)

summary_table <- data.frame(
  placement = c("Even", "Demand-based"),
  mean_served = c(
    mean(simulation_results$even_served),
    mean(simulation_results$demand_served)
  ),
  mean_unserved = c(
    mean(simulation_results$even_unserved),
    mean(simulation_results$demand_unserved)
  ),
  mean_served_percentage = c(
    mean(simulation_results$even_served /
           pmax(simulation_results$total_requests, 1)) * 100,
    mean(simulation_results$demand_served /
           pmax(simulation_results$total_requests, 1)) * 100
  )
)

differences <- simulation_results$demand_served -
  simulation_results$even_served

difference_mean <- mean(differences)
difference_confidence_interval <- t.test(differences)$conf.int

paste("\nAverage additional requests served per day:",
    difference_mean, "\n")
paste("95% confidence interval:",
    difference_confidence_interval[1], "to", difference_confidence_interval[2], 
    "\n")

print(summary_table)

write.csv(
  simulation_results,
  "results/daily_simulation_results.csv",
  row.names = FALSE
)
write.csv(
  summary_table,
  "results/placement_summary.csv",
  row.names = FALSE
)

png("results/served_requests_boxplot.png", width = 900, height = 600)
boxplot(
  simulation_results$even_served,
  simulation_results$demand_served,
  names = c("Even", "Demand-based"),
  main = "Requests Served per Simulated Day",
  ylab = "Requests served"
)
dev.off()

png("results/paired_differences.png", width = 900, height = 600)
hist(
  differences,
  breaks = 20,
  main = "Daily Difference in Requests Served",
  xlab = "Demand-based minus even"
)
abline(v = 0, lty = 2)
dev.off()

paste("\nAnalysis complete. Results saved in results/.\n")
