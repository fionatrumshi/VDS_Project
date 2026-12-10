# =============================================================================
# Shiny App: Tracking overtime key factors driving machine learning progress of
#            AI/ML models.
# =============================================================================

library(shiny)
library(ggplot2)
library(plotly)
library(dplyr)
library(tidyr)
library(lubridate)
library(scales)

app_title <- "Key factors driving machine learning progress of AI/ML models"

# change path if necessary
# UTF-8 + quote handling: abstracts contain quotes, commas and line breaks
all_models <- read.csv("all_ai_models.csv", sep = ",", quote = "\"",
                       encoding = "UTF-8", fileEncoding = "UTF-8",
                       stringsAsFactors = FALSE)
colnames(all_models)

# for clarity we change column names
colnames(all_models) <- sub("[.]$", "", colnames(all_models))
colnames(all_models) <- gsub("\\.\\.", "_", colnames(all_models))
colnames(all_models) <- gsub("\\.", "_", colnames(all_models))
# Check that Publication_date exists
if (!"Publication_date" %in% colnames(all_models)) {
  stop("Column 'Publication_date' not found. Found: ",
       paste(head(colnames(all_models), 10), collapse = ", "))
}

# Extract 4-digit year from any date format (YYYY-MM-DD, DD.MM.YYYY, MM/DD/YYYY)
date_chr <- as.character(all_models$Publication_date)
has_year <- grepl("(19|20)[0-9]{2}", date_chr)
all_models$Year <- NA_integer_
all_models$Year[has_year] <- as.integer(
  sub(".*?((19|20)[0-9]{2}).*", "\\1", date_chr[has_year])
)

valid_years <- all_models$Year[!is.na(all_models$Year)]
if (length(valid_years) == 0) {
  stop("No valid years found in Publication_date. Sample values: ",
       paste(head(date_chr, 5), collapse = ", "))
}

min_year <- min(valid_years)
max_year <- max(valid_years)
default_start <- min_year

# Column holding the model name (used in the Plot 2 hover tooltip).
# Falls back to the first column if no "Model"/"System" column exists.
model_name_col <- intersect(c("Model", "System", "Model_name", "Name"),
                            colnames(all_models))[1]
if (is.na(model_name_col)) model_name_col <- colnames(all_models)[1]

# Columns used by Plot 3 (with fallbacks in case the export names differ)
pick_col <- function(candidates) {
  hit <- intersect(candidates, colnames(all_models))
  if (length(hit) == 0) NA_character_ else hit[1]
}
org_type_col <- pick_col(c("Organization_categorization",
                           "Organization_categorization_from_Organization"))
dataset_col  <- pick_col(c("Training_dataset"))

# Placeholder values that are not real data sources (can be hidden in Plot 3)
placeholder_sources <- c("unspecified unreleased", "unknown", "unspecified",
                         "n/a", "na", "none")

# Max. number of model names listed per data point in the tooltip
max_names_in_tooltip <- 5

# =============================================================================
# Data preparation & plot function: Plot 1 (world map)
# =============================================================================

# Map of the World for the Organisations: "region of Organization" on a world
# map, with colour coding for the number of AI models created in the selected
# time span.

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

# Map colours: light yellow (few models) -> dark purple (many models).
# To use other colours, change this line, e.g.
#   colorRampPalette(c("#FEE8C8", "#B30000"))(k)   # light orange -> dark red
map_cols <- viridisLite::viridis(k, direction = -1)

# Stepped colour scale: one solid colour per class
stepped_scale <- unlist(lapply(seq_len(k), function(i) {
  list(list((i - 1) / k, map_cols[i]), list(i / k, map_cols[i]))
}), recursive = FALSE)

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

# Organization types of each model, e.g. "Industry,Academia" -> c("industry", "academia").
# Used to filter all plots by the organization type checkboxes in the header.
model_org_types <- lapply(
  strsplit(tolower(ifelse(is.na(all_models$Organization_categorization), "",
                          all_models$Organization_categorization)), ","),
  trimws
)


# =============================================================================
# Data preparation: Plot 4 (training code accessibility heat map)
# =============================================================================

# Many models are made by several organizations, e.g. Organization = "Google,Stanford University"
# with Organization_categorization = "Industry,Academia". We give every organization its own row.

# where a model lists as many types as organizations the i-th type belongs to the i-th organization
org_type_lookup <- all_models %>%
  filter(Organization != "", Organization_categorization != "") %>%
  mutate(org = strsplit(Organization, ","),
         org_type = strsplit(Organization_categorization, ",")) %>%
  filter(lengths(org) == lengths(org_type)) %>%
  select(org, org_type) %>%
  unnest(c(org, org_type)) %>%
  mutate(across(everything(), trimws)) %>%
  count(org, org_type) %>%
  group_by(org) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(Organization = org, org_type)

# one row per model x organization
org_data <- all_models %>%
  filter(!is.na(Organization) & Organization != "") %>%
  mutate(Training_code_accessibility = ifelse(
    is.na(Training_code_accessibility) | trimws(Training_code_accessibility) == "",
    "Missing", Training_code_accessibility)) %>%
  separate_rows(Organization, sep = ",") %>%
  mutate(Organization = trimws(Organization)) %>%
  inner_join(org_type_lookup, by = "Organization") %>%
  distinct(Model, Organization, .keep_all = TRUE)

access_levels <- c("Missing", "Unreleased", "Open (restricted use)",
                   "Open (non-commercial)", "Open source")

# Text colour of Plot 4 (plotly's default would be "#444444")
plotly_text_col <- "black"


# =============================================================================
# UI
# =============================================================================

ui <- fluidPage(
  
  tags$head(tags$style(HTML("
    h2, h4 { text-align: center; }
  "))),
  
  titlePanel(app_title),
  
  # Control bar at the top: the year range & the organization controls filters all plots,
  wellPanel(
    fluidRow(
      column(4,
             sliderInput(
               inputId = "year_range",
               label = "Publication Year",
               min = min_year,
               max = max_year,
               value = c(default_start, max_year),
               sep = ""
             )
      ),
      column(8,
             checkboxGroupInput(
               inputId = "org_types",
               label = "Type of organization",
               choices  = c("Industry", "Academia", "Research collective", "Government"),
               selected = c("Industry", "Academia", "Research collective"),
               inline   = TRUE
             ),
             h5("Missing Data"),
             checkboxInput(
               inputId = "include_missing",
               label = "Include missing / unknown data",
               value = FALSE
             )
      )
    )
  ),
  
  # 4 plots in a 2 x 2 grid below the control bar
  fluidRow(
    column(6,
           h4("AI models by country of over time"),
           plotlyOutput("plot1")
    ),
    column(6,
           h4("AI use cases over time"),
           # Domain / Task switch sits directly above its graph
           selectInput(
             inputId = "use_case_col",
             label = "Use Case Column",
             choices = c("Domain", "Task"),
             selected = "Domain",
             width = "200px"
           ),
           plotlyOutput("plot2")
    )
  ),
  
  fluidRow(
    column(6,
           h4("Top 5 training data sources"),
           plotlyOutput("plot3")
    ),
    column(6,
           h4("Code accessibility of leading organizations"),
           plotlyOutput("plot4")
    )
  )
)


# =============================================================================
# Server
# =============================================================================

server <- function(input, output, session) {
  
  # TRUE for models with at least one of the checked organization types
  org_keep <- reactive({
    validate(need(length(input$org_types) > 0, "Select at least one type of organization"))
    target <- tolower(input$org_types)
    vapply(model_org_types, function(x) any(x %in% target), logical(1))
  })
  
  # Plot 1: world map, models per country summed over the selected time span
  # and filtered by organization type (functions defined above)
  map_data_yr <- reactive({
    prepare_map_data(all_models[org_keep(), , drop = FALSE])
  })
  
  output$plot1 <- renderPlotly({
    req(input$year_range)
    p <- plot1_world_map(map_data_yr(), input$year_range[1], input$year_range[2])
    validate(need(!is.null(p), "No data for the selected years."))

    # Missing data: models without a country cannot be drawn on the map,
    # so their number is written below the map instead
    if (isTRUE(input$include_missing)) {
      country <- trimws(all_models$Country_of_organization)
      n_missing <- sum(org_keep() &
                         !is.na(all_models$Year) &
                         all_models$Year >= input$year_range[1] &
                         all_models$Year <= input$year_range[2] &
                         (is.na(country) | country == ""))
      p <- p %>% layout(annotations = list(
        text = paste0("Not on the map: ", n_missing,
                      ifelse(n_missing == 1, " model", " models"),
                      " with unknown country"),
        x = 0.5, y = 0, xref = "paper", yref = "paper",
        xanchor = "center", yanchor = "top",
        showarrow = FALSE, font = list(size = 12)
      ))
    }
    p
  })
  
  # Plot 2
  # Reactive dataset for Plot 2
  plot2_data <- reactive({
    req(input$year_range, input$use_case_col)
    top_n <- 12   # fixed number of use cases shown (the rest are grouped as "Other")
    
    df <- all_models[
      org_keep() &
        !is.na(all_models$Year) &
        all_models$Year >= input$year_range[1] &
        all_models$Year <= input$year_range[2],
      c("Year", input$use_case_col, model_name_col),
      drop = FALSE
    ]
    names(df) <- c("Year", "UseCase", "ModelName")
    df$UseCase <- trimws(as.character(df$UseCase))
    df$ModelName <- trimws(as.character(df$ModelName))

    # Missing data: models without a use case get their own "Missing" line
    # (only if missing data is included, otherwise they are dropped)
    no_use_case <- is.na(df$UseCase) | df$UseCase == ""
    if (isTRUE(input$include_missing)) {
      df$UseCase[no_use_case] <- "Missing"
    } else {
      df <- df[!no_use_case, , drop = FALSE]
    }
    
    # Always split multi-label entries (e.g., "Language,Vision") into separate rows
    if (nrow(df) > 0) {
      split_vals <- strsplit(df$UseCase, ",")
      n_rep <- lengths(split_vals)
      df <- data.frame(
        Year = rep(df$Year, n_rep),
        UseCase = trimws(unlist(split_vals)),
        ModelName = rep(df$ModelName, n_rep),
        stringsAsFactors = FALSE
      )
      df <- df[df$UseCase != "", , drop = FALSE]
    }
    
    validate(need(nrow(df) > 0, "No data available for the selected filters."))
    
    # Keep the top N categories and lump the rest into "Other".
    # "Missing" is never lumped into "Other": it always keeps its own line.
    counts_total <- sort(table(df$UseCase[df$UseCase != "Missing"]), decreasing = TRUE)
    top_cats <- names(counts_total)[seq_len(min(top_n, length(counts_total)))]
    df$UseCase <- ifelse(df$UseCase %in% c(top_cats, "Missing"), df$UseCase, "Other")

    # unique(): the data itself can contain a category called "Other"
    levels_order <- unique(c(top_cats,
                             if ("Other" %in% df$UseCase) "Other",
                             if ("Missing" %in% df$UseCase) "Missing"))
    df$UseCase <- factor(df$UseCase, levels = levels_order)
    
    # Aggregate counts per year and use case (filling missing years with 0)
    year_seq <- seq(min(df$Year), max(df$Year), by = 1)
    plot_df <- as.data.frame(
      table(
        Year = factor(df$Year, levels = year_seq),
        UseCase = df$UseCase
      ),
      responseName = "Models"
    )
    plot_df$Year <- as.integer(as.character(plot_df$Year))
    
    # Example model names per year / use case for the tooltip
    key_df   <- paste(df$Year, df$UseCase, sep = "|")
    key_plot <- paste(plot_df$Year, plot_df$UseCase, sep = "|")
    names_by_key <- tapply(df$ModelName, key_df, function(x) {
      x <- unique(x[!is.na(x) & x != ""])
      if (length(x) == 0) return("")
      shown <- head(x, max_names_in_tooltip)
      extra <- length(x) - length(shown)
      paste0(
        paste0("&#8226; ", shown, collapse = "<br>"),
        if (extra > 0) paste0("<br>... and ", extra, " more") else ""
      )
    })
    example_names <- unname(names_by_key[key_plot])
    example_names[is.na(example_names)] <- ""
    
    # Share of all models in that year (within the current filters)
    year_totals <- tapply(plot_df$Models, plot_df$Year, sum)
    share <- ifelse(
      year_totals[as.character(plot_df$Year)] > 0,
      100 * plot_df$Models / year_totals[as.character(plot_df$Year)],
      0
    )
    
    plot_df$Hover <- paste0(
      "<b>", plot_df$UseCase, "</b><br>",
      "Year: ", plot_df$Year, "<br>",
      "Models: ", plot_df$Models,
      " (", sprintf("%.1f", share), "% of that year)",
      ifelse(example_names != "",
             paste0("<br><br><i>Examples:</i><br>", example_names),
             "")
    )
    plot_df
  })
  
  # Plot 2: AI Use Cases Over Time (interactive line chart)
  output$plot2 <- renderPlotly({
    df <- plot2_data()
    n_cats <- nlevels(df$UseCase)
    
    # x axis: whole years only; with a single year plotly would otherwise
    # show no usable year label, so set range and ticks explicitly
    years <- sort(unique(df$Year))
    x_axis <- list(title = "Publication Year", tickformat = "d",
                   range = c(min(years) - 0.5, max(years) + 0.5))
    if (length(years) <= 15) {
      x_axis$tickvals <- years
      x_axis$ticktext <- as.character(years)
    }
    
    plot_ly(
      df,
      x = ~Year,
      y = ~Models,
      color = ~UseCase,
      colors = viridisLite::turbo(n_cats),
      type = "scatter",
      mode = "lines+markers",
      line = list(width = 2),
      marker = list(size = 6),
      # I(): keep the tooltip text as an array even when a line has only one
      # point (single selected year); otherwise plotly unboxes it and the
      # hover text does not show up
      text = ~I(Hover),
      hoverinfo = "text",
      hovertemplate = "%{text}<extra></extra>"
    ) %>%
      layout(
        hoverlabel = list(align = "left"),
        xaxis = x_axis,
        yaxis = list(title = "Number of AI Models", rangemode = "tozero"),
        legend = list(
          orientation = "h",
          x = 0, y = -0.3,
          title = list(text = paste0("<b>", input$use_case_col, "</b>"))
        ),
        hovermode = "closest"
      )
  })
  
  # Plot 3
  # Reactive dataset for Plot 3: top 5 training data sources for one org type
  plot3_data <- reactive({
    validate(
      need(length(input$org_types) > 0, "Select at least one type of organization"),
      need(!is.na(org_type_col), "Column 'Organization categorization' not found in the CSV."),
      need(!is.na(dataset_col),  "Column 'Training dataset' not found in the CSV.")
    )
    
    req(input$year_range)
    in_range <- !is.na(all_models$Year) &
      all_models$Year >= input$year_range[1] &
      all_models$Year <= input$year_range[2]
    
    df <- data.frame(
      OrgType = as.character(all_models[[org_type_col]][in_range]),
      Dataset = as.character(all_models[[dataset_col]][in_range]),
      stringsAsFactors = FALSE
    )
    df$OrgType[is.na(df$OrgType)] <- ""
    
    # A model can belong to several org types (e.g. "Industry,Academia"):
    # keep it if any of them is among the checked types (case-insensitive)
    org_split <- strsplit(df$OrgType, ",")
    target <- tolower(input$org_types)
    keep <- vapply(org_split, function(x) any(tolower(trimws(x)) %in% target), logical(1))
    df <- df[keep, , drop = FALSE]
    n_models_org <- nrow(df)
    
    org_label <- paste(input$org_types, collapse = ", ")
    validate(need(n_models_org > 0,
                  paste0("No models for organization type(s): ", org_label)))
    
    # Models without any data source info count as "Missing" (shown only if
    # missing data is included)
    df$Dataset <- trimws(as.character(df$Dataset))
    df$Dataset[is.na(df$Dataset) | df$Dataset == ""] <- "Missing"
    
    # A model can use several data sources: count each one (once per model)
    ds_split <- lapply(strsplit(df$Dataset, ","), function(x) unique(trimws(x)))
    sources <- unlist(ds_split)
    sources <- sources[!is.na(sources) & sources != ""]
    if (!isTRUE(input$include_missing)) {
      sources <- sources[!tolower(sources) %in% c("missing", placeholder_sources)]
    }
    validate(need(length(sources) > 0,
                  paste0("No training data source information for: ", org_label)))
    
    counts <- sort(table(sources), decreasing = TRUE)
    top <- head(counts, 5)
    
    out <- data.frame(
      Source = names(top),
      Models = as.integer(top),
      stringsAsFactors = FALSE
    )
    out$Source <- factor(out$Source, levels = out$Source)
    out$Hover <- paste0(
      "<b>", out$Source, "</b><br>",
      "Models trained on it: ", out$Models, "<br>",
      "Share of the top 5: ", sprintf("%.1f", 100 * out$Models / sum(out$Models)), "%<br>",
      "Used by ", sprintf("%.1f", 100 * out$Models / n_models_org),
      "% of all models of the selected types (N =", n_models_org, ")"
    )
    out
  })
  
  # Plot 3: interactive pie chart
  output$plot3 <- renderPlotly({
    df <- plot3_data()
    
    plot_ly(
      df,
      labels = ~Source,
      values = ~Models,
      type = "pie",
      sort = FALSE,
      textinfo = "percent",
      text = ~Hover,
      hovertemplate = "%{text}<extra></extra>",
      marker = list(
        colors = viridisLite::turbo(nrow(df), begin = 0.1, end = 0.9),
        line = list(color = "#FFFFFF", width = 1)
      )
    ) %>%
      layout(
        #title = list(text = paste0("Top 5 training data sources: ",
                                   #paste(input$org_types, collapse = ", ")),
                     #font = list(size = 14)),
        legend = list(orientation = "h", x = 0, y = -0.1)
      )
  })
  
  # Plot 4: heat map of training code accessibility by organization type
  heat_data <- reactive({
    validate(need(length(input$org_types) > 0, "Select at least one type of organization"))
    
    # keep organizations of the selected types
    req(input$year_range)
    selected <- org_data %>%
      filter(org_type %in% input$org_types,
             !is.na(Year),
             Year >= input$year_range[1], Year <= input$year_range[2])
    
    # drop models without accessibility info unless missing data is included
    levels_shown <- access_levels
    if (!isTRUE(input$include_missing)) {
      selected <- selected %>% filter(Training_code_accessibility != "Missing")
      levels_shown <- setdiff(access_levels, "Missing")
    }
    validate(need(nrow(selected) > 0, "No data for the selected organization types"))
    
    top_org <- selected %>%
      group_by(Organization) %>%
      summarise(n_models = n_distinct(Model)) %>%
      arrange(desc(n_models)) %>%
      slice_head(n = 10) %>%
      pull(Organization)
    
    selected %>%
      filter(Organization %in% top_org) %>%
      count(Organization, Training_code_accessibility) %>%
      filter(Training_code_accessibility %in% levels_shown) %>%
      complete(Organization, Training_code_accessibility = levels_shown,
               fill = list(n = 0)) %>%
      group_by(Organization) %>%
      mutate(prop = n / sum(n), N = sum(n)) %>%
      ungroup() %>%
      mutate(Organization = factor(Organization, levels = top_org),
             Training_code_accessibility = factor(Training_code_accessibility,
                                                  levels = levels_shown))
  })
  
  # Plot 4: interactive heat map (plotly). The number of models N of an
  # organization is not printed under its name any more: it appears in a
  # tooltip when hovering over the organization name or over one of its tiles.
  output$plot4 <- renderPlotly({
    d <- heat_data()
    org_order   <- levels(d$Organization)
    level_order <- levels(d$Training_code_accessibility)

    d <- d %>%
      mutate(Organization = as.character(Organization),
             Training_code_accessibility = as.character(Training_code_accessibility),
             Hover = paste0(
               "<b>", Organization, "</b> (N = ", N, " models)<br>",
               Training_code_accessibility, ": ", n,
               ifelse(n == 1, " model", " models"),
               " (", percent(prop, accuracy = 1), ")"))

    # N per organization, for the tooltip on the axis labels
    org_n <- d %>% distinct(Organization, N)
    org_n <- as.list(setNames(org_n$N, org_n$Organization))

    # percentages written in the tiles: white on dark tiles, black otherwise
    tile_labels <- lapply(seq_len(nrow(d)), function(i) list(
      x = d$Organization[i],
      y = d$Training_code_accessibility[i],
      text = percent(d$prop[i], accuracy = 1),
      showarrow = FALSE,
      font = list(size = 12,
                  color = if (d$prop[i] > 0.5) "white" else plotly_text_col)
    ))

    p <- plot_ly(
      d,
      x = ~Organization,
      y = ~Training_code_accessibility,
      z = ~prop,
      type = "heatmap",
      colorscale = list(c(0, 1), c("#F2F2F2", "#000080")),  # gray95 -> navyblue
      zmin = 0, zmax = 1,
      xgap = 2, ygap = 2,   # white lines between the tiles
      text = ~Hover,
      hovertemplate = "%{text}<extra></extra>",
      colorbar = list(title = "% of models", tickformat = ".0%", len = 0.8)
    ) %>%
      layout(
        font = list(color = plotly_text_col),
        annotations = tile_labels,
        hoverlabel = list(align = "left"),
        xaxis = list(title = "", tickangle = -45, showgrid = FALSE,
                     categoryorder = "array", categoryarray = org_order),
        yaxis = list(title = "Training code accessibility", showgrid = FALSE,
                     categoryorder = "array", categoryarray = level_order),
        plot_bgcolor = "white"
      )

    # Tooltip "N = ... models" when hovering over an organization name on the
    # x axis (plotly has no hover for axis labels, so this is added with JS)
    htmlwidgets::onRender(p, "
      function(el, x, orgN) {
        el._orgN = orgN;
        var tip = el.querySelector('.org-tip');
        if (!tip) {
          tip = document.createElement('div');
          tip.className = 'org-tip';
          tip.style.cssText = 'position:fixed; display:none; pointer-events:none;' +
            'background:white; border:1px solid #444; border-radius:3px;' +
            'padding:4px 8px; font-size:12px; color:black; z-index:1000;' +
            'white-space:nowrap; font-family:\"Open Sans\", verdana, arial, sans-serif;';
          el.appendChild(tip);
        }
        function bindLabels() {
          el.querySelectorAll('.xtick text').forEach(function(t) {
            var name = t.textContent;
            if (!(name in el._orgN)) return;
            var n = el._orgN[name];
            t.style.pointerEvents = 'all';
            t.style.cursor = 'help';
            t.onmouseenter = function(e) {
              tip.innerHTML = '<b>' + name + '</b><br>N = ' + n + (n == 1 ? ' model' : ' models');
              tip.style.display = 'block';
            };
            t.onmousemove = function(e) {
              tip.style.left = (e.clientX + 12) + 'px';
              tip.style.top  = (e.clientY + 12) + 'px';
            };
            t.onmouseleave = function() { tip.style.display = 'none'; };
          });
        }
        bindLabels();
        // plotly redraws the axis labels (e.g. after zooming): bind them again
        if (!el._orgTipBound) {
          el.on('plotly_afterplot', bindLabels);
          el._orgTipBound = true;
        }
      }
    ", data = org_n)
  })
}

# Run
shinyApp(ui = ui, server = server)
