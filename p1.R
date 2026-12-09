#> 1. Map of the World for the Organisations over Time: We would like to visualize
#> "region of Organization" on a world map with a scroll bar for the years and
#> colour coding for the number of AI Models created in each year.

# packages
library(dplyr)
library(tidyr)
library(lubridate)
library(plotly)

# change path if necessary
all_models <- read.csv("~/Desktop/Desktop/Master_TU/3. Semester/Visual Data Science/VDS_Project/datasets/all_ai_models.csv", sep = ",")

# for clarity we change column names (same as in the app)
colnames(all_models) <- sub("[.]$", "", colnames(all_models))
colnames(all_models) <- gsub("\\.\\.", "_", colnames(all_models))
colnames(all_models) <- gsub("\\.", "_", colnames(all_models))


# -----------------------------------------------------------------------------
# Data preparation
# -----------------------------------------------------------------------------

# Some models were created in several countries ("USA, UK"): we split them
# into one row per country. Country names are renamed to the names plotly uses.
map_data_yr <- all_models %>%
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

# Interval classes for the colour legend
map_breaks <- c(0, 10, 25, 50, 100, 400)
map_labels <- paste(head(map_breaks, -1), "to", tail(map_breaks, -1))
k <- length(map_labels)
map_cols <- colorRampPalette(c("gray80", "navyblue"))(k)

map_data_yr <- map_data_yr %>%
  mutate(bin = cut(n, breaks = map_breaks, include.lowest = TRUE, labels = FALSE))

# Stepped colour scale: one solid colour per class
stepped_scale <- unlist(lapply(seq_len(k), function(i) {
  list(list((i - 1) / k, map_cols[i]), list(i / k, map_cols[i]))
}), recursive = FALSE)


# -----------------------------------------------------------------------------
# Plot
# -----------------------------------------------------------------------------

plot_ly(
  map_data_yr,
  type = "choropleth",
  locationmode = "country names",
  locations = ~region,
  z = ~bin,
  frame = ~year,
  text = ~paste0(region, ": ", n, ifelse(n == 1, " Model", " Models")),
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
    title = "AI models by country of organization over time",
    geo = list(showframe = FALSE, showcoastlines = FALSE,
               landcolor = "#F7F7F7", showland = TRUE,
               projection = list(type = "natural earth"))
  ) %>%
  animation_opts(frame = 800, redraw = TRUE) %>%
  animation_slider(currentvalue = list(prefix = "Year: "))