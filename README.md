Bike-share Arrival Simulation

This repository contains two functions:

estimate_arrival_rates(): Estimates hourly customer arrival rates adjusted for bike availability.

simulate_arrivals(): Simulates customer arrivals using a non-homogeneous Poisson process and thinning.

Example

In R, load the functions using:

source("bike_functions.R")

Estimate rates using:

rates <- estimate_arrival_rates(data, window_start, window_end)

Simulate arrivals using:

simulate_arrivals(rates, start_time, end_time)# Bike-share Arrival Simulation
