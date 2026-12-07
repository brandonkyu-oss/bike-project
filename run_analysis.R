library(tidyverse)
library(lubridate)

source("bike_functions.R")

# SETTINGS

set.seed(1560)

fleet_size <- 100
repetitions <- 150
tz <- "America/New_York"

window_start <- as.POSIXct(
  "2022-02-16 00:00:00", tz = tz
)

window_end <- as.POSIXct(
  "2022-02-22 00:00:00", tz = tz
)

start <- as.POSIXct(
  "2022-02-23 00:00:00", tz = tz
)

end <- as.POSIXct(
  "2022-02-24 00:00:00", tz = tz
)


# IMPORT DATA

bike <- read_csv(
  "data/sample_bike.csv",
  col_types = cols(.default = col_character())
)


# ESTIMATE ARRIVAL RATES

raw_rates <- estimate_arrival_rates(
  bike, window_start, window_end
)

# Summarize missing rates

print(nrow(raw_rates))
print(sum(is.na(raw_rates$rate)))
print(mean(is.na(raw_rates$rate)))


# IMPUTE MISSING RATES

rates <- fill_missing_rates(raw_rates)

stopifnot(!anyNA(rates$rate))

# Expected daily requests

print(sum(rates$rate))


# GENERATE PLACEMENTS

stations <- sort(unique(c(
  rates$origin,
  rates$destination
)))

even <- even_placement(
  stations, fleet_size
)

demand <- demand_placement(
  rates, fleet_size
)

placements <- tibble(
  station = stations,
  even = as.numeric(even[stations]),
  demand = as.numeric(demand[stations])
)

print(placements, n = Inf)

stopifnot(sum(even) == fleet_size)
stopifnot(sum(demand) == fleet_size)


# SIMULATE ONE DAY

requests <- simulate_arrivals(
  rates, start, end
)

even_result <- evaluate_placement(
  requests, even
)

demand_result <- evaluate_placement(
  requests, demand
)

one_day_results <- tibble(
  placement = c("Even", "Demand-based"),
  served = c(
    even_result$served,
    demand_result$served
  ),
  unserved = c(
    even_result$unserved,
    demand_result$unserved
  )
)

print(one_day_results)


# REPEATED SIMULATIONS

set.seed(1560)

results <- tibble(
  day = seq_len(repetitions),
  even_served = numeric(repetitions),
  even_unserved = numeric(repetitions),
  demand_served = numeric(repetitions),
  demand_unserved = numeric(repetitions)
)

for (i in seq_len(repetitions)) {
  
  requests <- simulate_arrivals(
    rates, start, end
  )
  
  even_result <- evaluate_placement(
    requests, even
  )
  
  demand_result <- evaluate_placement(
    requests, demand
  )
  
  results$even_served[i] <- even_result$served
  
  results$even_unserved[i] <- even_result$unserved
  
  results$demand_served[i] <- demand_result$served
  
  results$demand_unserved[i] <- demand_result$unserved
  
  if (i %% 10 == 0) {
    print(paste("Completed simulation", i, "of", repetitions))
  }
}

results <- results %>%
  mutate(
    difference = demand_served - even_served
  )

print(head(results))

comparison <- tibble(
  placement = c("Even", "Demand-based"),
  
  mean_served = c(
    mean(results$even_served),
    mean(results$demand_served)
  ),
  
  mean_unserved = c(
    mean(results$even_unserved),
    mean(results$demand_unserved)
  ),
  
  sd_served = c(
    sd(results$even_served),
    sd(results$demand_served)
  )
) %>%
  mutate(
    service_rate = mean_served /
      (mean_served + mean_unserved)
  )

print(comparison)

# Average improvement

print(mean(results$difference))

# Paired confidence interval

paired_test <- t.test(
  results$demand_served,
  results$even_served,
  paired = TRUE,
  conf.level = 0.95
)

print(paired_test)

# Proportion of days demand-based placement wins

print(mean(results$difference > 0))