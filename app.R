#Residue explorer Shiny app

library(shiny)
library(ggplot2)
install.packages("nortest")
library(nortest)

source("functions.R")
source("R/helpers.R")

# Brand and Accessibility Color Log:
# Header: Nursery Teal (#2F7F7B) with white text
# Main background: Cream (#FFF8EE) with nursery teal headings
# Secondary sidebar: Lightened blush (#F6DCE3) instead of #E8A0B4 so text and borders
# remain visible while keeping close to the original colour
# Buttons: Sunshine (#F2B705) with dark teal/charcoal text (#1B3B39) for AA contrast

custom_css <- "
@import url('https://fonts.googleapis.com/css2?family=Nunito:wght@400;600;700;800&display=swap');

html, body{
  background-color: #FFF8EE;
  color: #2F7F7B;
  font-family: 'Nunito', -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sns-serif;
}
.app-header{
  background-color: #2F7F7B;
  color: #FFFFFF;
  padding: 18px 24px;
  border-bottom: 4px solid #F2B705
  margin-bottom: 20px;
}
.app-header h1 {
  margin:0;
  color: #FFFFFF;
  font-weight: 800;
  font-size: 1.85rem;
  letter-spacing: 0.2px;
}

.app-subtitle{
  margin: 4px 0 0 0;
  color: #FFF8EE;
  font-size: 0.95rem;
  font-weight: 600;
}

.sidebar-panel-box{
  background-color: #F6DCE3;
  border: 2px solid #2F7F7B;
  border-radius: 10px;
  padding: 16px;
  margin-bottom: 16px;
  color: #2F7F7B;
}

.sidebar-panel-box h3,
.sidebar-panel-box h4,
.sidebar-panel-box label {
  color: #2F7F7B;
  font-weight: 700;
}

.main-card {
  background-color: #FFFFFF;
  border: 1.5px solid #2F7F7B;
  border-radius: 10px;
  padding: 16px 18px;
  margin-bottom: 18px;
  color: #2F7F7B;
}

.main-card h3,
.main-card h4 {
  color: #2F7F7B;
  font-weight: 800;
  margin-top: 0;
}

.kpi-box {
  background-color: #FFFFFF;
  border: 2px solid #2F7F7B;
  border-left: 7px solid #2F7F7B;
  border-radius: 8px;
  padding: 12px 14px;
  margin-bottom: 16px;
  color: #2F7F7B;
}

.kpi-title {
  font-size: 0.85rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.4px;
  color: #2F7F7B;
}

.kpi-value {
  font-size: 1.6rem;
  font-weight: 800;
  color: #2F7F7B;
  margin: 4px 0;
}

.kpi-note {
  font-size: 0.85rem;
  color: #2F7F7B;
}

.btn-sunshine,
.btn-default.btn-sunshine {
  background-color: #2F7F7B;
  color: #1B3B39;
  border: 2px solid #2F7F7B;
  font-weight: 700;
  border-radius: 6px;
}

.btn-sunshine:hover,
.btn-sunshine:focus {
  background-color: #DCA504;
  color: #1B3B39;
  border-color: #2F7F7B;
}

.status-banner {
  background-color: #FFF8EE
  border: 1.5px dashed #2F7F7B;
  border-radius: 8px;
  padding: 12px 14px;
  color: #2F7F7B;
  font-weight: 600
}
"
ui <- fluidPage(
  title = "Residue Explorer - ThinTin Toy Traders",
  tags$head(
    tags$style(HTML(custom_css))
  ),
  
  # Header
  div(
    class = "app-header",
    h1("Residue Explorer"),
    p(class = "app-subtitle", "ThinTin Toy Traders - Lubricant Residue Quality Analysis")
  ),
  
  fluidRow(
    # Left sidebar - upload, selection, spec thresholds, exports
    column(
      width = 4,
      div(
        class = "sidebar-panel-box",
        h3("1. Data & Filters"),
        fileInput(
          inputID = "residue_file",
          label = "Upload Testing CSV File",
          accept = c(".csv", "text/csv")
        ),
        uiOutput("product_selector_ui"),
        uiOutput("date_range_ui")
      ),
      
      div(
        class = "sidebar-panel-box",
        h3("2. Investigation Limits"),
        numericInput(
          inputID = "run_threshold",
          label = "Run Threshold (µg/part)",
          value = 70,
          min = 0,
          step = 1
        ),
        numericInput(
          inputID = "run_length",
          label = "Consecutive Run Length",
          value = 3,
          min = 1,
          step = 1
        ),
        numericInput(
          inputID = "single_threshold",
          label = "Single Investigation Limit (µg/part)",
          value = 140,
          min = 0,
          step = 1
        )
      ),
      
      div(
        class = "sidebar-panel-box",
        h3("3. Export Plots"),
        downloadButton("dl_timeseries_png", "Download Time-Series Plot", class = "btn-sunshine"),
        br(), br(),
        downloadButton("d1_density_png", "Download Density Plot", class = "btn-sunshine")
      )
    ),
    
    # Main content area
    column(
      width = 8,
      uiOutput("upload_status_ui"),
      
      fluidRow(
        column(
          width = 4,
          div(
            class = "kpi-box",
            div(cass = "kpi-title", "Zero-Residue Results"),
            div(class = "kpi-value", textOutput("zero_count_out", inline = TRUE)),
            div(class = "kpi-note", "Exact 0 µg/part (active & kept)")
          )
        ),
        column(
          width = 4,
          div(
            class = "kpi-box",
            div(class = "kpi-title", "Positive-Residue Results"),
            div(class = "kpi-value", textOutput("pos_count_out", inline = TRUE)),
            div(class = "kpi-note", "Strictly > 0 µg/part")
          )
        ),
        column(
          width = 4,
          div(
            class = "kpi-box",
            div(class = "kpi-title", "Anderson-Darling p-value"),
            div(class = "kpi-value", textOutput("ad_pvalue_out", inline = TRUE)),
            div(class = "kpi-note", textOutput("ad_pvalue_out", inline = TRUE))
          )
          )
        ),
      div(
        class = "main-card",
        h3("Production-Day Time Series"),
        p("Click a plotted point to inspect its date and original CSV row number."),
        plotOutput("timeseries_plot", click = "plot_click", height = "320px")
      ),
      
      div(
        class = "main-card",
        h3("Clicked point & flagged points review"),
        tableOutput("clicked_point_table"),
        hr(),
        uiOutput("flagged_points_ui")
        ),
      
      div(
        class = "main-card",
        h3("Positive-Residue Density Plot"),
        plotOutput("density_plot", height = "280px")
      )  
    )
  )
)

server <- function(input, output, session){
  output$upload_status_ui <- renderUI({
    div(
      class = "status-banner",
      "UI shell ready. Upload a ThinTin CSV file on the left once Step 3 server logic is connected."
    )
  })
}

shinyApp(ui = ui, server = server)



























