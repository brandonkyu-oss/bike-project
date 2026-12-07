#Problem 5

library(tidyverse)
library(lubridate)


estimate_arrival_rates <- function(data, window_start, window_end) {
  
  tz <- "America/New_York"
  
  required <- c("start_station", "end_station",
                "start_time", "end_time")
  
  if (!all(required %in% names(data))) {
    stop("Required columns are missing")
  }
  
  window_start <- as.POSIXct(window_start, tz = tz)
  window_end <- as.POSIXct(window_end, tz = tz)
  
  if (length(window_start) != 1 ||
      length(window_end) != 1 ||
      is.na(window_start) ||
      is.na(window_end) ||
      window_end <= window_start) {
    stop("Invalid observation window")
  }
  
  if (format(window_start, "%H:%M:%S", tz = tz) != "00:00:00" ||
      format(window_end, "%H:%M:%S", tz = tz) != "00:00:00") {
    stop("Observation window must contain complete days")
  }
  
  n_days <- as.numeric(
    as.Date(window_end, tz = tz) -
      as.Date(window_start, tz = tz)
  )
  
  bike <- data %>%
    mutate(
      row_id = row_number(),
      start_station = as.character(start_station),
      end_station = as.character(end_station),
      start_time = parse_date_time(
        as.character(start_time),
        orders = c("ymd HMS", "ymd HM"),
        tz = tz
      ),
      end_time = parse_date_time(
        as.character(end_time),
        orders = c("ymd HMS", "ymd HM"),
        tz = tz
      )
    )
  
  if (anyNA(bike$start_station) ||
      anyNA(bike$end_station) ||
      any(bike$start_station == "R" &
          bike$end_station == "R")) {
    stop("Invalid station labels")
  }
  
  # Construct departures
  
  departures <- bike %>%
    filter(start_station != "R") %>%
    transmute(
      row_id,
      station = start_station,
      time = start_time,
      inventory_change = -1L,
      event_type = if_else(end_station == "R", "R", "C"),
      priority = if_else(end_station == "R", 4L, 2L)
    )
  
  # Construct arrivals
  
  arrivals <- bike %>%
    filter(end_station != "R") %>%
    transmute(
      row_id,
      station = end_station,
      time = end_time,
      inventory_change = 1L,
      event_type = if_else(start_station == "R", "R", "C"),
      priority = if_else(start_station == "R", 1L, 3L)
    )
  
  events <- bind_rows(departures, arrivals) %>%
    arrange(time, priority, row_id)
  
  if (anyNA(events$time)) {
    stop("Missing or invalid event times")
  }
  
  stations <- sort(unique(events$station))
  
  # Reconstruct station inventories
  
  history <- events %>%
    group_by(station) %>%
    mutate(inventory = cumsum(inventory_change)) %>%
    ungroup()
  
  if (any(history$inventory < 0)) {
    warning("Negative station inventories detected")
  }
  
  # Construct hourly boundaries
  
  boundaries <- seq(
    window_start,
    window_end,
    by = "hour"
  )
  
  # Calculate availability for each station
  
  availability <- map_dfr(stations, function(s) {
    
    station_history <- history %>%
      filter(station == s)
    
    event_times <- as.numeric(station_history$time)
    
    # Split time at every event and hourly boundary
    
    times <- sort(unique(c(
      as.numeric(boundaries),
      event_times[
        event_times > as.numeric(window_start) &
          event_times < as.numeric(window_end)
      ]
    )))
    
    interval_start <- head(times, -1)
    interval_end <- tail(times, -1)
    
    # Find inventory at the beginning of each interval
    
    index <- findInterval(interval_start, event_times)
    
    inventory <- c(0, station_history$inventory)[index + 1]
    
    tibble(
      origin = s,
      hour = hour(
        as.POSIXct(
          interval_start,
          origin = "1970-01-01",
          tz = tz
        )
      ),
      duration = interval_end - interval_start,
      available_time = if_else(
        inventory > 0,
        duration,
        0
      )
    ) %>%
      group_by(origin, hour) %>%
      summarise(
        availability = sum(available_time) / sum(duration),
        .groups = "drop"
      )
  })
  
  # Count customer departures within the window
  
  observed <- bike %>%
    filter(
      start_station != "R",
      end_station != "R",
      start_time >= window_start,
      start_time < window_end
    ) %>%
    mutate(hour = hour(start_time)) %>%
    count(
      origin = start_station,
      destination = end_station,
      hour,
      name = "departures"
    )
  
  # Include combinations with zero observed departures
  
  rates <- expand_grid(
    origin = stations,
    destination = stations,
    hour = 0:23
  ) %>%
    left_join(
      observed,
      by = c("origin", "destination", "hour")
    ) %>%
    mutate(
      departures = replace_na(departures, 0L),
      observed_rate = departures / n_days
    ) %>%
    left_join(
      availability,
      by = c("origin", "hour")
    ) %>%
    mutate(
      rate = if_else(
        availability > 0,
        observed_rate / availability,
        NA_real_
      )
    ) %>%
    select(
      origin,
      destination,
      hour,
      observed_rate,
      availability,
      rate
    )
  
  return(rates)
}

# Problem 6

simulate_arrivals <- function(rates, start_time, end_time) {
  
  tz <- "America/New_York"
  
  start_time <- as.POSIXct(start_time, tz = tz)
  end_time <- as.POSIXct(end_time, tz = tz)
  
  if (length(start_time) != 1 ||
      length(end_time) != 1 ||
      is.na(start_time) ||
      is.na(end_time) ||
      end_time < start_time) {
    stop("Invalid simulation window")
  }
  
  required <- c("origin", "destination", "hour", "rate")
  
  if (!all(required %in% names(rates))) {
    stop("Required columns are missing")
  }
  
  if (any(!is.finite(rates$rate[!is.na(rates$rate)])) ||
      any(rates$rate < 0, na.rm = TRUE)) {
    stop("Rates must be finite and nonnegative")
  }
  
  if (anyNA(rates$rate)) {
    stop("Missing rates must be imputed before simulation")
  }
  
  arrivals <- tibble(
    origin = character(),
    destination = character(),
    arrival_time = as.POSIXct(character(), tz = tz)
  )
  
  pairs <- rates %>%
    distinct(origin, destination)
  
  for (i in seq_len(nrow(pairs))) {
    
    s <- pairs$origin[i]
    t <- pairs$destination[i]
    
    pair_rates <- rates %>%
      filter(origin == s, destination == t) %>%
      arrange(hour)
    
    if (!identical(as.integer(pair_rates$hour), 0:23) ||
        anyNA(pair_rates$hour)) {
      stop("Each pair must have exactly 24 hourly rates")
    }
    
    M <- max(pair_rates$rate)
    
    if (M == 0) {
      next
    }
    
    candidate_time <- start_time
    
    candidates <- as.POSIXct(character(), tz = tz)
    
    # Generate candidate arrivals
    
    repeat {
      
      waiting_time <- rexp(1, rate = M) * 3600
      
      candidate_time <- candidate_time + waiting_time
      
      if (candidate_time >= end_time) {
        break
      }
      
      candidates <- c(candidates, candidate_time)
    }
    
    # Accept or reject candidates
    
    for (j in seq_along(candidates)) {
      
      u <- candidates[j]
      
      h <- lubridate::hour(u)
      
      hourly_rate <- pair_rates$rate[
        pair_rates$hour == h
      ]
      
      acceptance_probability <- hourly_rate / M
      
      if (runif(1) < acceptance_probability) {
        
        arrivals <- bind_rows(
          arrivals,
          tibble(
            origin = s,
            destination = t,
            arrival_time = u
          )
        )
      }
    }
  }
  
  arrivals <- arrivals %>%
    arrange(arrival_time)
  
  return(arrivals)
}

fill_missing_rates <- function(rates) {
  
  overall_mean <- mean(rates$rate, na.rm = TRUE)
  
  if (!is.finite(overall_mean)) {
    stop("No known rates available")
  }
  
  rates <- rates %>%
    group_by(origin, destination) %>%
    mutate(
      rate = if_else(
        is.na(rate),
        mean(rate, na.rm = TRUE),
        rate
      )
    ) %>%
    ungroup() %>%
    mutate(
      rate = replace_na(rate, overall_mean)
    )
  
  return(rates)
}

even_placement <- function(stations, fleet_size) {
  
  stations <- sort(unique(as.character(stations)))
  n <- length(stations)
  
  bikes <- rep(fleet_size %/% n, n)
  remainder <- fleet_size %% n
  
  if (remainder > 0) {
    bikes[seq_len(remainder)] <-
      bikes[seq_len(remainder)] + 1
  }
  
  names(bikes) <- stations
  
  return(bikes)
}

demand_placement <- function(rates, fleet_size) {
  
  stations <- sort(unique(c(
    rates$origin,
    rates$destination
  )))
  
  demand <- sapply(stations, function(s) {
    sum(rates$rate[rates$origin == s])
  })
  
  if (sum(demand) == 0) {
    return(even_placement(stations, fleet_size))
  }
  
  exact <- fleet_size * demand / sum(demand)
  bikes <- floor(exact)
  
  remainder <- fleet_size - sum(bikes)
  
  if (remainder > 0) {
    
    indices <- order(
      exact - bikes,
      decreasing = TRUE
    )[seq_len(remainder)]
    
    bikes[indices] <- bikes[indices] + 1
  }
  
  names(bikes) <- stations
  
  return(bikes)
}

evaluate_placement <- function(requests, placement) {
  
  inventory <- placement
  served <- 0
  unserved <- 0
  
  requests <- requests %>%
    arrange(arrival_time)
  
  for (i in seq_len(nrow(requests))) {
    
    s <- as.character(requests$origin[i])
    t <- as.character(requests$destination[i])
    
    if (!all(c(s, t) %in% names(inventory))) {
      stop("Unknown station")
    }
    
    if (inventory[s] > 0) {
      
      inventory[s] <- inventory[s] - 1
      inventory[t] <- inventory[t] + 1
      
      served <- served + 1
      
    } else {
      
      unserved <- unserved + 1
    }
    
    stopifnot(all(inventory >= 0))
    stopifnot(sum(inventory) == sum(placement))
  }
  
  return(list(
    served = served,
    unserved = unserved,
    final_inventory = inventory
  ))
}