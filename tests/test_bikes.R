library(tidyverse)
library(testthat)

source("bike_functions.R")

set.seed(1560)

# PART 1: RATE ESTIMATION

tiny_bike <- tibble(
  start_station = c("R", "A"),
  end_station = c("A", "B"),
  start_time = c(
    "2022-02-16 09:00:00",
    "2022-02-17 09:00:00"
  ),
  end_time = c(
    "2022-02-16 09:00:00",
    "2022-02-17 09:10:00"
  )
)

tiny_rates <- estimate_arrival_rates(
  tiny_bike,
  "2022-02-16 00:00:00",
  "2022-02-18 00:00:00"
)

# Known observed and adjusted rates

test_rate <- tiny_rates %>%
  filter(
    origin == "A",
    destination == "B",
    hour == 9
  )

expect_equal(test_rate$observed_rate, 0.5)
expect_equal(test_rate$availability, 0.5)
expect_equal(test_rate$rate, 1)

# Zero availability

zero_availability <- tiny_rates %>%
  filter(
    origin == "B",
    destination == "A",
    hour == 7
  )

expect_equal(zero_availability$availability, 0)
expect_true(is.na(zero_availability$rate))

# Available bikes but no departures

zero_departures <- tiny_rates %>%
  filter(
    origin == "A",
    destination == "B",
    hour == 10
  )

expect_equal(zero_departures$observed_rate, 0)
expect_equal(zero_departures$availability, 0.5)
expect_equal(zero_departures$rate, 0)

# Invalid observation window

expect_error(
  estimate_arrival_rates(
    tiny_bike,
    "2022-02-18 00:00:00",
    "2022-02-16 00:00:00"
  )
)

print("Rate estimation tests passed")


# PART 2: MISSING RATES

missing_rates <- tibble(
  origin = c("A", "A", "B", "B"),
  destination = c("B", "B", "A", "A"),
  hour = c(0, 1, 0, 1),
  rate = c(4, NA, NA, NA)
)

filled <- fill_missing_rates(missing_rates)

expect_equal(filled$rate, c(4, 4, 4, 4))
expect_false(anyNA(filled$rate))

filled_tiny_rates <- fill_missing_rates(tiny_rates)

expect_false(anyNA(filled_tiny_rates$rate))
expect_true(all(filled_tiny_rates$rate >= 0))

print("Missing rate tests passed")


# PART 3: ARRIVAL SIMULATION

start <- as.POSIXct(
  "2022-02-23 00:00:00",
  tz = "America/New_York"
)

end <- as.POSIXct(
  "2022-02-24 00:00:00",
  tz = "America/New_York"
)

# Zero arrival rates

zero_rates <- tibble(
  origin = "A",
  destination = "B",
  hour = 0:23,
  rate = 0
)

zero_result <- simulate_arrivals(
  zero_rates, start, end
)

expect_equal(nrow(zero_result), 0)

expect_equal(
  names(zero_result),
  c("origin", "destination", "arrival_time")
)

expect_s3_class(zero_result$arrival_time, "POSIXct")

# Positive constant rates

positive_rates <- zero_rates %>%
  mutate(rate = 10)

positive_result <- simulate_arrivals(
  positive_rates, start, end
)

expect_true(nrow(positive_result) > 0)
expect_true(all(positive_result$arrival_time >= start))
expect_true(all(positive_result$arrival_time < end))
expect_false(is.unsorted(positive_result$arrival_time))

# Valid station labels

expect_true(all(positive_result$origin == "A"))
expect_true(all(positive_result$destination == "B"))

# Zero-length simulation window

empty_result <- simulate_arrivals(
  positive_rates, start, start
)

expect_equal(nrow(empty_result), 0)

# Invalid simulation window

expect_error(
  simulate_arrivals(positive_rates, end, start)
)

# Missing arrival rates

unknown_rates <- zero_rates
unknown_rates$rate[1] <- NA_real_

expect_error(
  simulate_arrivals(unknown_rates, start, end)
)

# Arrivals only during hour 9

hourly_rates <- zero_rates %>%
  mutate(rate = if_else(hour == 9, 100, 0))

hourly_result <- simulate_arrivals(
  hourly_rates, start, end
)

expect_true(nrow(hourly_result) > 0)

expect_true(
  all(lubridate::hour(hourly_result$arrival_time) == 9)
)

# Check acceptance probabilities

M <- max(hourly_rates$rate)
probabilities <- hourly_rates$rate / M

expect_true(all(probabilities >= 0))
expect_true(all(probabilities <= 1))

# Compare simulated counts with theoretical expectation

set.seed(1560)

constant_rates <- zero_rates %>%
  mutate(rate = 2)

counts <- replicate(200, {
  nrow(simulate_arrivals(
    constant_rates, start, end
  ))
})

# Expected count = 2 * 24 = 48

print(mean(counts))

expect_true(abs(mean(counts) - 48) < 2)

print("Arrival simulation tests passed")


# PART 4: PLACEMENT GENERATION

# Even placement

even <- even_placement(c("A", "B", "C"), 10)

expect_equal(sum(even), 10)
expect_equal(unname(even), c(4, 3, 3))
expect_true(all(even >= 0))

# Demand-based placement

placement_rates <- tibble(
  origin = c("A", "B"),
  destination = c("B", "A"),
  hour = c(0, 0),
  rate = c(8, 2)
)

demand <- demand_placement(
  placement_rates, 10
)

expect_equal(sum(demand), 10)
expect_equal(unname(demand), c(8, 2))
expect_true(all(demand >= 0))

# Zero demand

no_demand <- demand_placement(zero_rates, 10)

expect_equal(
  no_demand,
  even_placement(c("A", "B"), 10)
)

print("Placement generation tests passed")


# PART 5: PLACEMENT EVALUATION

requests <- tibble(
  origin = c("A", "A", "B", "B"),
  destination = c("B", "B", "B", "A"),
  arrival_time = 1:4
)

placement <- c(A = 1, B = 0)

result <- evaluate_placement(
  requests, placement
)

expect_equal(result$served, 3)
expect_equal(result$unserved, 1)

expect_equal(
  result$final_inventory,
  c(A = 1, B = 0)
)

# Conservation of bikes

expect_equal(
  sum(result$final_inventory),
  sum(placement)
)

# Nonnegative inventories

expect_true(all(result$final_inventory >= 0))

# All requests accounted for

expect_equal(
  result$served + result$unserved,
  nrow(requests)
)

# No requests

empty_evaluation <- evaluate_placement(
  zero_result, placement
)

expect_equal(empty_evaluation$served, 0)
expect_equal(empty_evaluation$unserved, 0)

expect_equal(
  empty_evaluation$final_inventory,
  placement
)

print("Placement evaluation tests passed")


# PART 6: SMALL INTEGRATED SIMULATION

set.seed(1560)

small_even <- even_placement(c("A", "B"), 2)

small_demand <- demand_placement(
  filled_tiny_rates, 2
)

small_requests <- simulate_arrivals(
  filled_tiny_rates, start, end
)

small_even_result <- evaluate_placement(
  small_requests, small_even
)

small_demand_result <- evaluate_placement(
  small_requests, small_demand
)

expect_equal(sum(small_even), 2)
expect_equal(sum(small_demand), 2)

expect_equal(
  small_even_result$served +
    small_even_result$unserved,
  nrow(small_requests)
)

expect_equal(
  small_demand_result$served +
    small_demand_result$unserved,
  nrow(small_requests)
)

print("Integrated simulation test passed")

print("All bike tests passed!")


