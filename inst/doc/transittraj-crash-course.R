## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----eval = FALSE, echo = TRUE------------------------------------------------
# install.packages("transittraj")

## ----setup, message = FALSE, warning = FALSE----------------------------------
library(transittraj)
library(tidytransit)
library(dplyr)
library(tidyr)

## -----------------------------------------------------------------------------
lineE_avl <- lacmta_avl %>%
  filter(route_id == "804" &
           direction_id == 0)

## -----------------------------------------------------------------------------
lineE_shape <- get_shape_geometry(gtfs = lacmta_gtfs,
                                  shape = "804EB_RC_221121",
                                  project_crs = 32611)

## -----------------------------------------------------------------------------
# -- Steps 1 & 2: Buffer and Project --
lineE_distances <- get_linear_distances(
  avl_df = lineE_avl,
  shape_geometry = lineE_shape,
  project_crs = 32611,
  clip_buffer = 50 # meters
)

# -- Step 3: Cleaning Overlapping Subtrips --
lineE_cleaned_subtrips <- clean_overlapping_subtrips(
  distance_df = lineE_distances,
  check_operator = FALSE,
  remove_single_observations = TRUE,
  remove_non_overlapping = TRUE
)

# -- Step 4: Cleaning Outlying Jumps --
lineE_no_jumps <- clean_jumps(
  distance_df = lineE_cleaned_subtrips,
  max_median_deviation = 80, # meters
  min_median_deviation = -80, # meters
  t_cutoff = Inf
)

# -- Step 5: Trim Deadheading Tails --
lineE_trimmed <- trim_trips(
  distance_df = lineE_no_jumps,
  trim_type = "both"
)

# -- Step 6: Clean Insufficient Trips --
lineE_cleaned_imcompletes <- clean_incomplete_trips(
  distance_df = lineE_trimmed,
  min_trip_distance = 1000, # meters
  min_trip_duration = 120, # seconds
  max_distance_gap = 1000 # meters
)

# -- Step 7: Monotonic Enforcement --
lineE_mono <- make_monotonic(
  distance_df = lineE_cleaned_imcompletes,
  correct_speed = TRUE,
  add_distance_error = 0.001,
  direction = "bidirectional"
)

## -----------------------------------------------------------------------------
lineE_traj <- get_trajectory_fun(
  distance_df = lineE_mono
)

## -----------------------------------------------------------------------------
summary(lineE_traj)

## ----out.width = "100%", dpi = 600, fig.align = "center"----------------------
plot(lineE_traj)

## ----out.width = "100%", dpi = 600, fig.align = "center"----------------------
expo_dist <- 20156.7
plot_trajectory(
  # Data setup
  trajectory = lineE_traj,
  distance_lims = c(expo_dist - 300,
                    expo_dist + 300),
  timestep = 1,
  # Format trajectory
  traj_color = "#2f6ff8",
  traj_alpha = 0.8,
  traj_width = 0.6,
  center_trajectories = TRUE,
  # Add features
  feature_distances = data.frame(name = "Expo / USC",
                                 distance = expo_dist),
  feature_type = "longdash",
  feature_color = "grey40",
  feature_width = 0.8,
  feature_alpha = 0.8,
  # Label features
  label_field = "name",
  label_pos = "right",
  label_alpha = 0.9
)

## ----out.width = "100%", dpi = 600, fig.align = "center"----------------------
plot_trajectory(
  # Data setup
  trajectory = lineE_traj,
  distance_lims = c(expo_dist - 300,
                    expo_dist + 300),
  timestep = 1,
  # Format trajectory
  traj_color = "viridis",
  traj_alpha = 0.8,
  traj_width = 0.6,
  center_trajectories = TRUE,
  # Add features
  feature_distances = data.frame(name = "Expo / USC",
                                 distance = expo_dist),
  feature_type = "longdash",
  feature_color = "grey40",
  feature_width = 0.8,
  feature_alpha = 0.8,
  # Label features
  label_field = "name",
  label_pos = "right",
  label_alpha = 0.9
)

## -----------------------------------------------------------------------------
# Set analysis timestep
expo_tstep <- 0.5

# Interpoalte along all trips' trajectories
lineE_expo <- predict(
  object = lineE_traj,
  distance_lims = c(expo_dist - 150,
                    expo_dist + 150),
  timestep = expo_tstep,
  deriv = c(0, 1)
)

head(lineE_expo)

## -----------------------------------------------------------------------------
lineE_expo_piv <- lineE_expo %>%
  pivot_wider(id_cols = c("trip_id_performed", "event_timestamp"),
              names_from = "deriv", names_glue = "interp_{.name}",
              values_from = "interp") %>%
  rename(distance = interp_0,
         speed = interp_1)

head(lineE_expo_piv)

## -----------------------------------------------------------------------------
stop_cutoff <- 1.34 # m/s ~ 3 mph
expo_stops <- lineE_expo_piv %>%
  # Find points stopped
  mutate(is_stopped = speed < stop_cutoff,
         is_stopped = as.numeric(is_stopped)) %>%
  # Find total number of points each trip is stopped
  group_by(trip_id_performed) %>%
  summarize(n_stopped = sum(is_stopped)) %>%
  ungroup() %>%
  # Find time equivalent of number stopped
  mutate(t_stopped = n_stopped * expo_tstep) %>%
  select(trip_id_performed, t_stopped)

print(expo_stops)

