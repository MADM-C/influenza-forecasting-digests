# ============================
#
#  FLU BURDEN CLASSIFICATION
#
# ============================

# This script calculates percentile thresholds for classifying location
# specific flu burden based on the past 5 flu seasons during the same
# epidemiological week.

# Analysis excludes California due to limited data availability

source("02_functions_packages.R")

# ----- Set Season/Date Information -----

# Update Date for File Pulls
current_date <- as.Date("2026/11/06")#Sys.Date()
reference_date <- get_reference_date(current_date)
current_mmwr <- MMWRweek(reference_date)$MMWRweek


# ----- Pull Raw Historical Data  -----

historical_data <- getURL(latest_data_url) |>
  read_csv() |>
  dplyr::filter(location %in% locations$location,
                target %in% c("Flu ED visits pct")) |>
  mutate(target_end_date = as.Date(target_end_date)) |> 
  # select only the past 5 seasons
  dplyr::filter(target_end_date >= as.Date("2021/08/01"))

# ----- Format Historical Data -----

current_season_year <- if (month(reference_date) >= 8) year(reference_date) else year(reference_date) - 1

cat(sprintf("Current season: %d/%d\n", current_season_year, current_season_year + 1))

historical_data <- create_historical_seasons(historical_data, reference_date)

n_historical_seasons <- n_distinct(historical_data$season_year)

cat(sprintf("Historical seasons available: %d\n", n_historical_seasons))

# ----- Percentiles for Location, MMWR -----

# 3 week rolling for the current week +/- 1 week
historic_percentiles <- historical_data |>
  # Determine max week per location/season (usually 52, occasionally 53)
  group_by(location) |>
  mutate(max_week = max(mmwr_week, na.rm = TRUE)) |>
  ungroup() |>
  # Duplicate each observation across -1, 0, and +1 week offsets
  crossing(offset = -1:1) |>
  mutate(
    target_week = ((mmwr_week - 1 + offset) %% max_week) + 1
  ) |> 
  group_by(location, mmwr_week = target_week) |>
  summarise(
    q90 = quantile(observation, 0.90, na.rm = TRUE),
    q50 = quantile(observation, 0.50, na.rm = TRUE),
    .groups = "drop"
  )
  
  saveRDS(historic_percentiles, file = "00_historic_percentiles")
  
  # ----- Current Week Categorization Visualization -----
  
  # data frame with percentiles and capped range for visualization
  df_loc <- purrr::imap_dfr(location_list, \(x, loc) {
    tibble(
      location = loc,
      q50 = x$percentiles$q50,
      q90 = x$percentiles$q90,
      median_val = x$ensemble |>
        filter(target_end_date == reference_date) |>
        pull(median)
    )
  }) |>
    mutate(
      max_cap = max(q90, median_val, na.rm = TRUE) * 1.15,
      location = fct_reorder(location, q90)
    )
  
  # data frame indicating the width of the percentile ranges
  df_bars <- df_loc |>
    mutate(
      LOW = q50,
      MODERATE = q90 - q50,
      HIGH = pmax(0, max_cap - q90)
    ) |>
    pivot_longer(c(LOW, MODERATE, HIGH), names_to = "burden", values_to = "width") |>
    mutate(burden = factor(burden, levels = c("HIGH", "MODERATE", "LOW")))
  
  # create visualization for all locations
  
  ggplot() +
    geom_col(
      data = df_bars,
      aes(x = width, y = location, fill = burden),
      width = 0.65, alpha = 0.85
    ) +
    # Label q50 break point
    geom_text(
      data = df_loc,
      aes(x = q50, y = location, label = round(q50, 1)),
      vjust = -1.1,hjust = 1, size = 4, color = "black", fontface = "bold"
    ) +
    # Label q90 break point
    geom_text(
      data = df_loc,
      aes(x = q90, y = location, label = round(q90, 1)),
      vjust = -1.1, hjust = -0.5, size = 4, color = "black", fontface = "bold"
    ) +
    # Forecast median dot
    geom_point(
      data = df_loc,
      aes(x = median_val, y = location),
      size = 2.8, color = "black"
    ) +
    scale_fill_manual(
      values = c("LOW" = "darkgreen", "MODERATE" = "#D95F02", "HIGH" = "darkred"),
      breaks = c("LOW", "MODERATE", "HIGH")
    ) +
    # Add extra vertical breathing room so top bar labels don't clip
    scale_y_discrete(expand = expansion(mult = c(0.05, 0.12))) +
    labs(
      title = "Flu Burden Threshold Intervals & Current Forecast by Location",
      subtitle = "Labels show 50th and 90th percentile cutoffs; dot shows current ensemble median",
      x = "Forecast Value",
      y = NULL,
      fill = "Burden Level"
    ) +
    theme_minimal() +
    theme(legend.position = "top")
