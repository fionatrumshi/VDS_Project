# =============================================================================
# Shiny App: Tracking overtime key factors driving machine learning progress of
#            AI/ML models.
# =============================================================================

library(shiny)
library(ggplot2)

app_title <- "Key factors driving machine learning progress of AI/ML models"

# change path if necessary
all_models <- read.csv("~/Desktop/Desktop/Master_TU/3. Semester/Visual Data Science/VDS_Project/datasets/all_ai_models.csv", sep = ",")
colnames(all_models)

# for clarity we change color names
colnames(all_models) <- sub("[.]$", "", colnames(all_models))
colnames(all_models) <- gsub("\\.\\.", "_", colnames(all_models))
colnames(all_models) <- gsub("\\.", "_", colnames(all_models))

# UI
ui <- fluidPage(

  titlePanel(app_title),

  sidebarLayout(

    # Sidebar
    sidebarPanel(
      width = 3

      # add inputs here, e.g. selectInput(), sliderInput(), dateRangeInput()

    ),

    # Main panel: 4 plots in a 2 x 2 grid 
    mainPanel(
      width = 9,

      fluidRow(
        column(6,
          h4("Plot 1"),
          plotOutput("plot1")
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
          h4("Plot 4"),
          plotOutput("plot4")
        )
      )
    )
  )
)

# Server 
server <- function(input, output, session) {

  # Plot 1 
  output$plot1 <- renderPlot({

  })

  # Plot 2 
  output$plot2 <- renderPlot({

  })

  # Plot 3 
  output$plot3 <- renderPlot({

  })

  # Plot 4 
  output$plot4 <- renderPlot({

  })
}

# Run
shinyApp(ui = ui, server = server)
