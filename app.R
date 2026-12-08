# =============================================================================
# Shiny App: Tracking overtime key factors driving machine learning progress of
#            AI/ML models.
# =============================================================================
library(shiny)
library(ggplot2)
library(dplyr)
library(tidyr)
library(lubridate)
library(scales)
library(plotly)

app_title <- "Key factors driving machine learning progress of AI/ML models"

# change path if necessary
all_models <- read.csv("~/Desktop/Desktop/Master_TU/3. Semester/Visual Data Science/VDS_Project/datasets/all_ai_models.csv", sep = ",")

# for clarity we change column names
colnames(all_models) <- sub("[.]$", "", colnames(all_models))
colnames(all_models) <- gsub("\\.\\.", "_", colnames(all_models))
colnames(all_models) <- gsub("\\.", "_", colnames(all_models))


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
  # 4 plots in a 2 x 2 grid
  fluidRow(
    column(6,
           h4("AI models by country of organization over time"),
           plotlyOutput("plot1")
    ),
    column(6,
           h4("Plot 2"),
           plotOutput("plot2")
    )
  ),
  
  fluidRow(
    column(6,
           h4("Plot 3"),
           plotOutput("plot3")
    ),
    column(6,
           h4("Code accessibility of leading organizations by type"),
           checkboxGroupInput(
             "org_type",
             "Type of organization:",
             choices  = c("Industry", "Academia", "Research collective"),
             selected = c("Industry", "Academia", "Research collective"),
             inline   = TRUE
           ),
           plotOutput("plot4")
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
  output$plot2 <- renderPlot({
    
  })
  
  # Plot 3
  output$plot3 <- renderPlot({
    
  })
  
  # Plot 4: heat map of training code accessibility by organization type
  heat_data <- reactive({
    validate(need(length(input$org_type) > 0, "Select at least one type of organization"))
    
    # keep organizations of the selected types
    selected <- org_data %>%
      filter(org_type %in% input$org_type)
    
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