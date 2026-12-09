#> 1. Map of the World for the Organisations: We would like to visualize
#> "region of Organization" on a world map, with colour coding for the number of
#> AI models created in the selected time span.
#>
#> This file is loaded by app.R with source("plot1_world_map.R").
#> It expects `all_models` to be loaded and its column names cleaned (see app.R).
#> To use it on its own, see the example at the bottom.

library(dplyr)
library(tidyr)
library(lubridate)
library(plotly)


# -----------------------------------------------------------------------------
# Data preparation
# -----------------------------------------------------------------------------

# Number of models per country and year.
# Some models were created in several countries ("USA, UK"): we split them
# into one row per country. Country names are renamed to the names plotly uses.
prepare_map_data <- function(all_models) {
  all_models %>%
    filter(!is.na(Country_of_organization) & Country_of_organization != "") %>%
    mutate(year = year(ymd(Publication_date))) %>%
    filter(!is.na(year)) %>%
    rename(region = Country_of_organization) %>%
    select(region, year) %>%
    separate_rows(region, sep = ",\\s*") %>%
    mutate(region = recode(region,
                           "United States of America" = "USA",
                           "United Kingdom of Great Britain and Northern Ireland" = "UK",
                           "Korea (Republic of)" = "South Korea",
                           "Iran (Islamic Republic of)" = "Iran",
                           "Czechia" = "Czech Republic",
                           "Hong Kong" = "China",
                           "Macao" = "China")) %>%
    filter(region != "Multinational") %>%
    count(region, year) %>%
    arrange(year)
}

# Interval classes for the colour legend. Counts are summed over the time span,
# so the classes go up to several thousand (last class is open-ended)
map_breaks <- c(0, 10, 25, 50, 100, 250, 500, 1000, Inf)
map_labels <- c(paste(head(map_breaks, -2), "to", head(map_breaks[-1], -1)),
                paste("over", map_breaks[length(map_breaks) - 1]))
k <- length(map_labels)
map_cols <- colorRampPalette(c("gray80", "navyblue"))(k)

# Stepped colour scale: one solid colour per class
stepped_scale <- unlist(lapply(seq_len(k), function(i) {
  list(list((i - 1) / k, map_cols[i]), list(i / k, map_cols[i]))
}), recursive = FALSE)


# -----------------------------------------------------------------------------
# Plot
# -----------------------------------------------------------------------------

# map_data_yr: output of prepare_map_data(); year_from / year_to: time span
plot1_world_map <- function(map_data_yr, year_from, year_to, show_title = FALSE) {
  
  # Total number of models per country in the time span
  map_df <- map_data_yr %>%
    filter(year >= year_from, year <= year_to) %>%
    group_by(region) %>%
    summarise(n = sum(n), .groups = "drop") %>%
    mutate(bin = cut(n, breaks = map_breaks, include.lowest = TRUE, labels = FALSE))
  
  if (nrow(map_df) == 0) return(NULL)
  
  span <- if (year_from == year_to) as.character(year_from) else paste0(year_from, "-", year_to)
  
  plot_ly(
    map_df,
    type = "choropleth",
    locationmode = "country names",
    locations = ~region,
    z = ~bin,
    # I(): keeps hover text working when only one country has data
    text = ~I(paste0("<b>", region, "</b><br>",
                     n, ifelse(n == 1, " model", " models"), " (", span, ")")),
    hoverinfo = "text",
    colorscale = stepped_scale,
    zmin = 0.5,
    zmax = k + 0.5,
    marker = list(line = list(color = "white", width = 0.3)),
    colorbar = list(
      title = "Number of models",
      tickvals = seq_len(k),
      ticktext = map_labels,
      len = 0.6
    )
  ) %>%
    layout(
      title = if (show_title) paste0("AI models by country of organization, ", span) else NULL,
      geo = list(showframe = FALSE, showcoastlines = FALSE,
                 landcolor = "#F7F7F7", showland = TRUE,
                 projection = list(type = "natural earth"))
    )
}


# -----------------------------------------------------------------------------
# Example: run this file on its own (uncomment)
# -----------------------------------------------------------------------------

# all_models <- read.csv("datasets/all_ai_models.csv", sep = ",", quote = "\"",
#                        encoding = "UTF-8", fileEncoding = "UTF-8",
#                        stringsAsFactors = FALSE)
# colnames(all_models) <- sub("[.]$", "", colnames(all_models))
# colnames(all_models) <- gsub("\\.\\.", "_", colnames(all_models))
# colnames(all_models) <- gsub("\\.", "_", colnames(all_models))
# plot1_world_map(prepare_map_data(all_models), 2010, 2025, show_title = TRUE)

