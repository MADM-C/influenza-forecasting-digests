# ============================
#
#       DIGEST CONTENT
#
# ============================

# This script generates the plots and forecast interpretations for all locations
# and saves them into the location_list list.

# =================================
# FORECAST PLOTS & INTERPRETATIONS
# =================================

for (loc in names(location_list)) {
  
  # ----- forecast plot -----
  
  location_list[[loc]]$plot <- make_static_plot(loc)
  
  # save plots to output folder
  
  ggsave(
    filename = file.path("output", paste0(loc, ".png")),
    plot = location_list[[loc]]$plot,
    width = 2600, height = 2100,
    units = "px"
  )
  
  # ----- current week -----
  
  current_activity <- flu_activity(loc, time_horizon = "current")
  activity_color <- flu_activity_color(current_activity)
  
  current_week <- loc_current_week(loc)
  forecast_link <- hub_forecast_link(loc)
  # store only the interpretation text in the list
  location_list[[loc]]$current_week <- paste0("- ","<strong>","This week's ",paste0('<a href = "',forecast_link,'">forecast</a>'),
             ": ","</strong>",
             current_week,
             ifelse(metric(loc) == "Influenza hospital admissions", " hospital admissions", " of ED visits"),
             " are forecasted to be due to influenza by ",
             paste(fmt_date(reference_date)),".",
             "\n\n")

  
  # ----- 4wk outlook -----
  trend <- descriptor(loc)
  
  outlook_activity <- flu_activity(loc, time_horizon = "forecasted4wk")
  activity_color <- flu_activity_color(outlook_activity)
  
  prior_week <- loc_week_prior(loc)
  forecasted4wk <- loc_4wk_outlook(loc)
  # store only the interpretation text in the list
  location_list[[loc]]$four_week <- paste0("- ", "<strong>","4 week outlook: ","</strong>",
                                           "Models estimate the",
                                           ifelse(metric(loc) == "Influenza hospital admissions", " number of hospital admissions", "  percent of ED visits"),
                                           " due to influenza will ",
                                           trend,
                                           " from ",
                                           prior_week,
                                           " to a predicted ",
                                           forecasted4wk,
                                           " by ",
                                           paste0(fmt_date(reference_date + 21)),
                                           ". Overall flu activity is expected to be ",
                                           paste0('<strong style = "color:', activity_color,';">',outlook_activity,'</strong>'),
                                           ".",
                                           "\n\n")
}

