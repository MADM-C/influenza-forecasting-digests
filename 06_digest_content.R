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
  
  # burden will need to be turned into a function once a method is determined
  current_burden <- "TBD"
  burden_color <- "darkgreen"
  
  current_week <- loc_current_week(loc)
  forecast_link <- hub_forecast_link(loc)
  # store only the interpretation text in the list
  location_list[[loc]]$current_week <- paste0("- ","<strong>","This week's ",paste0('<a href = "',forecast_link,'">forecast</a>'),
             ": ","</strong>",
             "Forecasted influenza burden for this week is ",
             paste0('<strong style = "color: ',burden_color,';">',current_burden,'</strong>'),
             " based on data from previous seasons. ",
             current_week,
             ifelse(metric(loc) == "Influenza hospital admissions", " hospital admissions", " of ED visits"),
             " are forecasted to be due to influenza the week ending ", 
             paste(fmt_date(reference_date)),".","\n\n")

  
  # ----- 4wk outlook -----
  trend <- descriptor(loc)
  trend_color <- "black"
  
  outlook_burden <- "TBD"
  burden_color <- "darkgreen"
  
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
                                           " and burden will be ",
                                           paste0('<strong style = "color:',burden_color,';">',outlook_burden,'</strong>'),
                                           " by the week ending ",
                                           paste0(fmt_date(reference_date + 21)),
                                           ".","\n\n")
}

