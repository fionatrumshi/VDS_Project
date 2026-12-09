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
all_models <- read.csv("datasets/all_ai_models.csv", sep = ",", quote = "\"",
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
default_start <- if (min_year < 2010 && max_year >= 2015) 2010 else min_year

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
# Data preparation: Plot 1 (world map over time)
# =============================================================================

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

map_breaks <- c(0, 10, 25, 50, 100, 400)
map_labels <- paste(head(map_breaks, -1), "to", tail(map_breaks, -1))
k <- length(map_labels)
map_cols <- colorRampPalette(c("gray80", "navyblue"))(k)

map_data_yr <- map_data_yr %>%
  mutate(bin = cut(n, breaks = map_breaks, include.lowest = TRUE, labels = FALSE))

stepped_scale <- unlist(lapply(seq_len(k), function(i) {
  list(list((i - 1) / k, map_cols[i]), list(i / k, map_cols[i]))
}), recursive = FALSE)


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


# =============================================================================
# UI
# =============================================================================

ui <- fluidPage(
  
  tags$head(tags$style(HTML("
    h2, h4 { text-align: center; }
  "))),
  
  titlePanel(app_title),
  
  sidebarLayout(
    
    # Sidebar: one section per plot, each input only affects its own plot
    sidebarPanel(
      width = 3,
      
      h5("Plot 2: AI Use Cases Over Time"),
      
      sliderInput(
        inputId = "year_range",
        label = "Publication Year Range",
        min = min_year,
        max = max_year,
        value = c(default_start, max_year),
        sep = ""
      ),
      
      selectInput(
        inputId = "use_case_col",
        label = "Use Case Column",
        choices = c("Domain", "Task"),
        selected = "Domain"
      ),
      
      sliderInput(
        inputId = "top_n",
        label = "Top Use Cases to Display",
        min = 3,
        max = 12,
        value = 7,
        step = 1
      ),
      
      hr(),
      h5("Plot 3: Top 5 Training Data Sources"),
      
      selectInput(
        inputId = "plot3_org_type",
        label = "Organization Type",
        choices = c("Industry", "Academia", "Research collective", "Government"),
        selected = "Industry"
      ),
      
      checkboxInput(
        inputId = "hide_unspecified",
        label = "Hide unspecified / unknown sources",
        value = TRUE
      ),
      
      hr(),
      h5("Plot 4: Code Accessibility"),
      
      checkboxGroupInput(
        inputId = "plot4_org_type",
        label = "Type of organization:",
        choices  = c("Industry", "Academia", "Research collective"),
        selected = c("Industry", "Academia", "Research collective")
      )
    ),
    
    # Main panel: 4 plots in a 2 x 2 grid
    mainPanel(
      width = 9,
      
      fluidRow(
        column(6,
               h4("AI models by country of organization over time"),
               plotlyOutput("plot1")
        ),
        column(6,
               h4("AI use cases over time"),
               plotlyOutput("plot2")
        )
      ),
      
      fluidRow(
        column(6,
               h4("Top 5 training data sources by organization type"),
               plotlyOutput("plot3")
        ),
        column(6,
               h4("Code accessibility of leading organizations by type"),
               plotOutput("plot4")
        )
      )
    )
  )
)


# =============================================================================
# Server
# =============================================================================

server <- function(input, output, session) {
  
  # Plot 1: world map with year slider (plotly)
  output$plot1 <- renderPlotly({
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
        geo = list(showframe = FALSE, showcoastlines = FALSE,
                   landcolor = "#F7F7F7", showland = TRUE,
                   projection = list(type = "natural earth"))
      ) %>%
      animation_opts(frame = 800, redraw = TRUE) %>%
      animation_slider(currentvalue = list(prefix = "Year: "))
  })
  
  # Plot 2
  # Reactive dataset for Plot 2
  plot2_data <- reactive({
    req(input$year_range, input$use_case_col, input$top_n)
    
    df <- all_models[
      !is.na(all_models$Year) &
        all_models$Year >= input$year_range[1] &
        all_models$Year <= input$year_range[2],
      c("Year", input$use_case_col, model_name_col),
      drop = FALSE
    ]
    names(df) <- c("Year", "UseCase", "ModelName")
    df$UseCase <- trimws(as.character(df$UseCase))
    df$ModelName <- trimws(as.character(df$ModelName))
    df <- df[!is.na(df$UseCase) & df$UseCase != "", , drop = FALSE]
    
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
    
    # Keep the top N categories and lump the rest into "Other"
    counts_total <- sort(table(df$UseCase), decreasing = TRUE)
    top_cats <- names(counts_total)[seq_len(min(input$top_n, length(counts_total)))]
    df$UseCase <- ifelse(df$UseCase %in% top_cats, df$UseCase, "Other")
    
    # unique(): the data itself can contain a category called "Other"
    levels_order <- unique(c(top_cats, if ("Other" %in% df$UseCase) "Other"))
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
      text = ~Hover,
      hovertemplate = "%{text}<extra></extra>"
    ) %>%
      layout(
        xaxis = list(title = "Publication Year", tickformat = "d"),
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
    req(input$plot3_org_type)
    validate(
      need(!is.na(org_type_col), "Column 'Organization categorization' not found in the CSV."),
      need(!is.na(dataset_col),  "Column 'Training dataset' not found in the CSV.")
    )
    
    df <- data.frame(
      OrgType = as.character(all_models[[org_type_col]]),
      Dataset = as.character(all_models[[dataset_col]]),
      stringsAsFactors = FALSE
    )
    df$OrgType[is.na(df$OrgType)] <- ""
    
    # A model can belong to several org types (e.g. "Industry,Academia"):
    # keep it if any of them matches the selection (case-insensitive)
    org_split <- strsplit(df$OrgType, ",")
    target <- tolower(input$plot3_org_type)
    keep <- vapply(org_split, function(x) target %in% tolower(trimws(x)), logical(1))
    df <- df[keep, , drop = FALSE]
    n_models_org <- nrow(df)
    
    df$Dataset <- trimws(as.character(df$Dataset))
    df <- df[!is.na(df$Dataset) & df$Dataset != "", , drop = FALSE]
    validate(need(n_models_org > 0,
                  paste0("No models with organization type '", input$plot3_org_type, "'.")))
    
    # A model can use several data sources: count each one (once per model)
    ds_split <- lapply(strsplit(df$Dataset, ","), function(x) unique(trimws(x)))
    sources <- unlist(ds_split)
    sources <- sources[!is.na(sources) & sources != ""]
    if (isTRUE(input$hide_unspecified)) {
      sources <- sources[!tolower(sources) %in% placeholder_sources]
    }
    validate(need(length(sources) > 0,
                  paste0("No training data source information for '", input$plot3_org_type, "'.")))
    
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
      "% of all ", input$plot3_org_type, " models (", n_models_org, ")"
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
        title = list(text = paste0("Top 5 training data sources: ", input$plot3_org_type),
                     font = list(size = 14)),
        legend = list(orientation = "h", x = 0, y = -0.1)
      )
  })
  
  # Plot 4: heat map of training code accessibility by organization type
  heat_data <- reactive({
    validate(need(length(input$plot4_org_type) > 0, "Select at least one type of organization"))
    
    # keep organizations of the selected types
    selected <- org_data %>%
      filter(org_type %in% input$plot4_org_type)
    
    top_org <- selected %>%
      group_by(Organization) %>%
      summarise(n_models = n_distinct(Model)) %>%
      arrange(desc(n_models)) %>%
      slice_head(n = 10) %>%
      pull(Organization)
    
    selected %>%
      filter(Organization %in% top_org) %>%
      count(Organization, Training_code_accessibility) %>%
      complete(Organization, Training_code_accessibility = access_levels,
               fill = list(n = 0)) %>%
      group_by(Organization) %>%
      mutate(prop = n / sum(n), N = sum(n)) %>%
      ungroup() %>%
      mutate(Organization = factor(Organization, levels = top_org),
             Training_code_accessibility = factor(Training_code_accessibility,
                                                  levels = access_levels))
  })
  
  output$plot4 <- renderPlot({
    d <- heat_data()
    
    org_labels <- d %>%
      distinct(Organization, N) %>%
      mutate(label = paste0(Organization, "\n(N=", N, ")"))
    
    ggplot(d, aes(x = Organization, y = Training_code_accessibility, fill = prop)) +
      geom_tile(color = "white") +
      geom_text(aes(label = percent(prop, accuracy = 1), color = prop > 0.5), size = 3) +
      scale_color_manual(values = c("black", "white"), guide = "none") +
      scale_x_discrete(labels = setNames(org_labels$label, org_labels$Organization)) +
      scale_fill_gradient(low = "gray95", high = "navyblue",
                          labels = percent, limits = c(0, 1)) +
      labs(x = NULL, y = "Training code accessibility", fill = "% of models") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            panel.grid = element_blank())
  })
}

# Run
shinyApp(ui = ui, server = server)
