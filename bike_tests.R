library(tidyverse)
library(testthat)

source("~/Downloads/bike-project/bike_functions.R")

bike <- read_csv(
  "/Users/brandonyu/Desktop/STAT1560/Data/sample_bike.csv",
  col_types = cols(.default = col_character())
)

window_start <- as.POSIXct(
  "2022-02-16 00:00:00",
  tz = "America/New_York"
)

window_end <- as.POSIXct(
  "2022-02-22 00:00:00",
  tz = "America/New_York"
)

rates <- estimate_arrival_rates(
  bike,
  window_start,
  window_end
)

head(rates)

library(testthat)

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

# Test 1: Known observed and adjusted rates

test_rate <- tiny_rates %>%
  filter(
    origin == "A",
    destination == "B",
    hour == 9
  )

expect_equal(test_rate$observed_rate, 0.5)
expect_equal(test_rate$availability, 0.5)
expect_equal(test_rate$rate, 1)

# Test 2: Zero availability

zero_availability <- tiny_rates %>%
  filter(
    origin == "A",
    destination == "B",
    hour == 7
  )

expect_equal(zero_availability$availability, 0.5)

# Test 3: Available bikes but no departures

zero_departures <- tiny_rates %>%
  filter(
    origin == "A",
    destination == "B",
    hour == 10
  )

expect_equal(zero_departures$observed_rate, 0)
expect_equal(zero_departures$availability, 0.5)
expect_equal(zero_departures$rate, 0)

# Test 4: Invalid observation window

expect_error(
  estimate_arrival_rates(
    tiny_bike,
    "2022-02-18 00:00:00",
    "2022-02-16 00:00:00"
  )
)

test_rate


source("~/Downloads/bike-project/bike_functions.R")

set.seed(1560)

simulated <- simulate_arrivals(
  rates,
  "2022-02-23 00:00:00",
  "2022-02-24 00:00:00"
)

head(simulated)

nrow(simulated)

library(testthat)

# Test 1: Zero arrival rates

zero_rates <- tibble(
  origin = "A",
  destination = "B",
  hour = 0:23,
  rate = 0
)

zero_result <- simulate_arrivals(
  zero_rates,
  "2022-02-23 00:00:00",
  "2022-02-24 00:00:00"
)

expect_equal(nrow(zero_result), 0)

expect_equal(
  names(zero_result),
  c("origin", "destination", "arrival_time")
)

expect_s3_class(zero_result$arrival_time, "POSIXct")


# Test 2: Positive constant arrival rates

positive_rates <- zero_rates %>%
  mutate(rate = 10)

set.seed(1560)

positive_result <- simulate_arrivals(
  positive_rates,
  "2022-02-23 00:00:00",
  "2022-02-24 00:00:00"
)

start <- as.POSIXct(
  "2022-02-23 00:00:00",
  tz = "America/New_York"
)

end <- as.POSIXct(
  "2022-02-24 00:00:00",
  tz = "America/New_York"
)

expect_true(nrow(positive_result) > 0)

expect_true(
  all(positive_result$arrival_time >= start)
)

expect_true(
  all(positive_result$arrival_time < end)
)

expect_false(
  is.unsorted(positive_result$arrival_time)
)


# Test 3: Zero-length simulation window

empty_result <- simulate_arrivals(
  positive_rates,
  start,
  start
)

expect_equal(nrow(empty_result), 0)


# Test 4: Invalid simulation window

expect_error(
  simulate_arrivals(positive_rates, end, start)
)


# Test 5: Arrivals only during hour 9

hourly_rates <- zero_rates %>%
  mutate(rate = if_else(hour == 9, 100, 0))

hourly_result <- simulate_arrivals(
  hourly_rates,
  start,
  end
)

expect_true(nrow(hourly_result) > 0)

expect_true(
  all(lubridate::hour(hourly_result$arrival_time) == 9)
)

head(hourly_result)


