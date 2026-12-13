# Residue explorer Shiny app
library(shiny)
library(ggplot2)
library(nortest)
source("functions.R")
source("R/helpers.R")
# Above block loads core Shiny UI/server framework, ggplot2 for charts, nortest
# for the Anderson-Darling test, and business defined functions are before 
# UI and server run.

# Brand and Accessibility Color Log:
# Header: Nursery Teal (#2F7F7B) with white text
# Main background: Cream (#FFF8EE) with nursery teal headings
# Secondary sidebar: Lightened blush (#F6DCE3) instead of #E8A0B4 so text and borders
# remain visible while keeping close to the original colour
# Buttons: Sunshine (#F2B705) with dark teal/charcoal text (#1B3B39) for AA contrast

custom_css <- "
@import url('https://fonts.googleapis.com/css2?family=Nunito:wght@400;600;700;800&display=swap');

/* Base page styling has a warm cream background with Nunito font and fallbacks if not available */

html, body{
  background-color: #FFF8EE;
  color: #2F7F7B;
  font-family: 'Nunito', -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif;
}

/* Top banner with title */

.app-header{
  background-color: #2F7F7B;
  color: #FFFFFF;
  padding: 18px 24px;
  border-bottom: 4px solid #F2B705;
  margin-bottom: 20px;
}
.app-header h1 {
  margin: 0;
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

/* Sidebar containers for imports, exports, and data value controls */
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

/* Main panel with plots and review tables */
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

/* KPI cards above time-series plot */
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

/* High contrast download buttons using sunshine accent */
.btn-sunshine,
.btn-default.btn-sunshine {
  background-color: #F2B705;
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

/* Status banner above KPI cards, this will house messages about data files */
.status-banner {
  background-color: #FFF8EE;
  border: 1.5px dashed #2F7F7B;
  border-radius: 8px;
  padding: 12px 14px;
  margin-bottom: 16px;
  color: #2F7F7B;
  font-weight: 600;
}

/* Center table headers and cells, !important overrides default*/
.main-card table th,
.main-card table td {
  text-align: center !important;
  vertical-align: middle !important;
}

/* Add in reset button for investigation limits */
.reset-icon-btn {
  width: 34px;
  height: 34px;
  padding: 0;
  border-radius: 50% !important;
  display: inline-flex;
  align-items: center;
  justify-content: center;
  background-color: #FFF8EE;
  color: #1B3B39;
  border: 1.5px solid #2F7F7B;
}

.reset-icon-btn:hover {
  background-color: #2F7F7B;
  color: #FFFFFF;
}

.reset-icon-btn:focus-visible {
  outline: 3px solid #1B3B39;
  outline-offset: 2px;
}

"

# Define User Interface as two-column layout with controls (inputs, exports) on 
# the left (width = 4) and status, KPIs, interactive plots, and review tables
# on the right (width = 8)
ui <- fluidPage(
  title = "Residue Explorer - ThinTin Toy Traders",
  tags$head(
    tags$style(HTML(custom_css))
  ),

  # Header to display app name
  div(
    class = "app-header",
    h1("Residue Explorer"),
    p(class = "app-subtitle", "ThinTin Toy Traders - Lubricant Residue Quality Analysis")
  ),

  fluidRow(
    # Left sidebar: upload, date and product selection, investigation thresholds, exports
    column(
      width = 4,
      div(
        class = "sidebar-panel-box",
        h3("1. Data & Filters"),
        fileInput(
          inputId = "residue_file",
          label = "Upload Testing CSV File",
          accept = c(".csv", "text/csv")
        ),
      # Product and date range availability are dynamic according to what's available
      # in the data file
        uiOutput("product_selector_ui"),
        uiOutput("date_range_ui")
      ),
    # Investigation limit inputs each have a reset button which resets to defined 
    # defaults to make things easier for user.
    # aria-label creates small tooltip upon hover to ensure user is clear on what the
    # button will do.
      div(
        class = "sidebar-panel-card",
        h3("2. Investigation Limits"),
        div(
          style = "display: flex; align-items: flex-end; gap: 8px; margin-bottom: 10px;",
          div(
            style = "flex: 1; min-width: 0;",
            numericInput("run_threshold", "Run Threshold (µg/part)", value = 70, min = 0, step = 1)
          ),
          div(
            style = "margin-bottom: 15px;",
            actionButton(
              inputId = "reset_run_threshold",
              label = NULL,
              icon = icon("rotate-left"),
              class = "reset-icon-btn",
              title = "Reset Run Threshold to default (70)",
              `aria-label` = "Reset Run Threshold to default (70)"
            )
          )
        ),
        div(
          style = "display: flex; align-items: flex-end; gap: 8px; margin-bottom: 10px;",
          div(
            style = "flex: 1; min-width: 0;",
            numericInput("run_length", "Consecutive Run Length", value = 3, min = 1, step = 1)
          ),
          div(
            style = "margin-bottom: 15px;",
            actionButton(
              inputId = "reset_run_length",
              label = NULL,
              icon = icon("rotate-left"),
              class = "reset-icon-btn",
              title = "Reset Consecutive Run Length to default (3)",
              `aria-label` = "Reset Consecutive Run Length to default (3)"
            )
          )
        ),
        div(
          style = "display: flex; align-items: flex-end; gap: 8px;",
          div(
            style = "flex: 1; min-width: 0;",
            numericInput("single_threshold", "Single Investigation Limit (µg/part)", value = 140, min = 0, step = 1)
          ),
          div(
            style = "margin-bottom: 15px;",
            actionButton(
              inputId = "reset_single_threshold",
              label = NULL,
              icon = icon("rotate-left"),
              class = "reset-icon-btn",
              title = "Reset Single Investigation Limit to default (140)",
              `aria-label` = "Reset Single Investigation Limit to default (140)"
            )
          )
        )
      ),
    # Export controls to download PNG plots
      div(
        class = "sidebar-panel-box",
        h3("3. Export Plots"),
        downloadButton("dl_timeseries_png", "Download Time-Series Plot", class = "btn-sunshine"),
        br(), br(),
        downloadButton("dl_density_png", "Download Density Plot", class = "btn-sunshine")
      )
    ),

    # Main content area: status banner, KPI cards, time series, flagged and clicked 
    # points review, and density plot
    column(
      width = 8,
      uiOutput("upload_status_ui"),

      fluidRow(
        column(
          width = 4,
          div(
            class = "kpi-box",
            div(class = "kpi-title", "Zero-Residue Results"),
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
            div(class = "kpi-note", textOutput("ad_note_out", inline = TRUE))
          )
        )
      ),
      
    # Time series plot with click interaction enabled so users can inspect individual
    # observations
      div(
        class = "main-card",
        h3("Production-Day Time Series"),
        p("Click a plotted point to inspect its date and original data row number."),
        plotOutput("timeseries_plot", click = "plot_click", height = "320px")
      ),
    # Show clicked points above flagged data table, blank if no clicked point
      div(
        class = "main-card",
        h3("Clicked Point & Flagged Points Review"),
        tableOutput("clicked_point_table"),
        hr(),
        uiOutput("flagged_points_ui")
      ),
    # Dedicated panel for viewing and restoring excluded rows so users can
    # reintroduce removed observations even if all flagged rows were removed.
    div(
      class = "main-card",
      h4("Excluded Data Rows"),
      uiOutput("excluded_rows_ui")
    ),
    
    # Density plot that shows strictly above zero residue measurements
      div(
        class = "main-card",
        h3("Positive-Residue Density Plot"),
        plotOutput("density_plot", height = "280px")
      )
    )
  )
)

# Server logic: manages reactive data loading, threshold resets, filtering,
# summary metrics, plotting, interactive table inspection, and PNG downloads
server <- function(input, output, session) {
  # Tracks excluded data rows, upon new upload, initializes empty
  removed_rows <- reactiveVal(integer(0))
  
  # Parse and validate uploaded CSV inside tryCatch so the plots do not crash,
  # instead there is an error message shown
  raw_load <- reactive({
    req(input$residue_file)
    tryCatch(
      list(ok = TRUE, payload = validate_and_load_csv(input$residue_file$datapath), error = NULL),
      error = function(e) list(ok = FALSE, payload = NULL, error = conditionMessage(e))
    )
  })
  
  # Reset observers restore each data limit back to its default value
  observeEvent(input$reset_run_threshold, {
    updateNumericInput(session, "run_threshold", value = 70)
  })
  
  observeEvent(input$reset_run_length, {
    updateNumericInput(session, "run_length", value = 3)
  })
  
  observeEvent(input$reset_single_threshold, {
    updateNumericInput(session, "single_threshold", value = 140)
  })
  
  # Clear removed-row tracking when new CSV uploaded
  observeEvent(input$residue_file, {
    removed_rows(integer(0))
  })
  # Render excluded row IDs and restore controls whenever rows have been removed;
  # allows both selective restoration or restoring all excluded rows at once.
  output$excluded_rows_ui <- renderUI({
    rem <- removed_rows()
    if (length(rem) == 0) {
      return(p("No data rows are currently removed."))
    }
    
    tagList(
      p(sprintf("Removed data row(s): %s", paste(rem, collapse = ", "))),
      selectInput(
        inputId = "rows_to_restore",
        label = "Select Row(s) to Restore (optional)",
        choices = rem,
        multiple = TRUE
      ),
      actionButton(
        inputId = "restore_selected_rows",
        label = "Restore Selected Rows",
        class = "btn-sunshine"
      ),
      actionButton(
        inputId = "restore_all_rows",
        label = "Restore All Removed Rows"
      )
    )
  })
  
  # Restore only the chosen row IDs while keeping other removals intact
  observeEvent(input$restore_selected_rows, {
    req(input$rows_to_restore)
    to_restore <- as.integer(input$rows_to_restore)
    removed_rows(setdiff(removed_rows(), to_restore))
  })
  
  # Restore every removed row at once
  observeEvent(input$restore_all_rows, {
    removed_rows(integer(0))
  })
  
  # Display prompt banner before upload, red banner and reason upon failure,
  # or summary counts if the file is valid.
  output$upload_status_ui <- renderUI({
    if (is.null(input$residue_file)) {
      div(
        class = "status-banner",
        "Upload a ThinTin CSV file on the left to begin exploring residue results."
      )
    } else {
      res <- raw_load()
      if (!isTRUE(res$ok)) {
        div(
          class = "status-banner",
          style = "border-style: solid; border-color: #B42318; color: #B42318;",
          paste("File validation error:", res$error)
        )
      } else {
        n_rows <- nrow(res$payload$data)
        n_prods <- length(res$payload$products)
        div(
          class = "status-banner",
          sprintf(
            "Loaded %s (%d rows, %d product column%s).",
            input$residue_file$name,
            n_rows,
            n_prods,
            if (n_prods == 1) "" else "s"
          )
        )
      }
    }
  })
  
  # Expose validated payload only when validation succeeded
  loaded_bundle <- reactive({
    res <- raw_load()
    req(isTRUE(res$ok))
    res$payload
  })
  
  # Populate product choices from upload's product column headers
  output$product_selector_ui <- renderUI({
    bundle <- loaded_bundle()
    selectInput(
      inputId = "selected_product",
      label = "Product",
      choices = bundle$products,
      selected = bundle$products[1]
    )
  })
  
  # Populate date bounds based on minimum and maximum dates in file
  # These dates are not determined by min and max dates in file by product to keep
  # the range consistent. 
  output$date_range_ui <- renderUI({
    bundle <- loaded_bundle()
    dateRangeInput(
      inputId = "date_range",
      label = "Production Date Range",
      start = bundle$min_date,
      end = bundle$max_date,
      min = bundle$min_date,
      max = bundle$max_date
    )
  })
  
  # Reactive series: filters by product and date range, sorts chronologically,
  # computed flags with current thresholds, and excludes removed rows
  active_series_df <- reactive({
    bundle <- loaded_bundle()
    req(input$selected_product, input$date_range)
    
    series_df <- prepare_product_series(
      df = bundle$data,
      product = input$selected_product,
      date_range = input$date_range,
      run_threshold = input$run_threshold,
      run_length = input$run_length,
      single_threshold = input$single_threshold
    )
    req(!is.null(series_df))
    
    if (length(removed_rows()) > 0) {
      series_df <- series_df[!(series_df$.data_row %in% removed_rows()), , drop = FALSE]
      rownames(series_df) <- NULL
    }
    
    series_df
  })
  
  # Shared summary is reactive so KPIs and density plot use the same calculations
  metrics_summary <- reactive({
    compute_residue_metrics(active_series_df())
  })
  
  output$zero_count_out <- renderText({
    metrics_summary()$zero_count
  })
  
  output$pos_count_out <- renderText({
    metrics_summary()$positive_count
  })
  
  # Format p-value for display, round very small values to < 0.0001 for a clean display
  output$ad_pvalue_out <- renderText({
    p_val <- metrics_summary()$ad_p
    if (is.na(p_val)) {
      "N/A"
    } else if (p_val < 0.0001) {
      "< 0.0001"
    } else {
      formatC(p_val, format = "f", digits = 4)
    }
  })
  
  output$ad_note_out <- renderText({
    metrics_summary()$ad_note
  })
  
# Build the time-series plot using color and shape to distinguish between flagged
  # versus normal points, so colorblind users will be able to distinguish between the two.
 build_timeseries_plot <- reactive({
    df <- active_series_df()
    req(nrow(df) > 0)

    df$status_label <- ifelse(
      isTRUE_vec(df$flagged),
      "Flagged (Limit / Run)",
      "Within Limits"
    )

    ggplot(df, aes(x = date, y = residue)) +
      geom_hline(
        yintercept = input$run_threshold,
        linetype = "dashed",
        color = "#1D4E89",
        linewidth = 0.75
      ) +
      geom_hline(
        yintercept = input$single_threshold,
        linetype = "dotted",
        color = "#B45309",
        linewidth = 0.9
      ) +
      geom_line(color = "#1B3B39", linewidth = 0.8) +
      geom_point(
        aes(color = status_label, shape = status_label, size = status_label)
      ) +
      scale_color_manual(
        values = c(
          "Within Limits" = "#1B3B39",
          "Flagged (Limit / Run)" = "#B45309"
        ),
        name = "Result Status"
      ) +
      scale_shape_manual(
        values = c(
          "Within Limits" = 16,
          "Flagged (Limit / Run)" = 17
        ),
        name = "Result Status"
      ) +
      scale_size_manual(
        values = c(
          "Within Limits" = 2.7,
          "Flagged (Limit / Run)" = 4.3
        ),
        guide = "none"
      ) +
      labs(
        title = paste("Residue Over Time -", input$selected_product),
        x = "Production Date",
        y = "Residue (µg/part)"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        plot.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.background = element_rect(fill = "#FFF8EE", color = NA),
        panel.grid.minor = element_blank(),
        text = element_text(color = "#1B3B39"),
        axis.text = element_text(color = "#1B3B39"),
        axis.title = element_text(color = "#1B3B39", face = "bold"),
        plot.title = element_text(color = "#1B3B39", face = "bold")
      )
  })
 
# Build density plot for values > 0 with rug ticks
  build_density_plot <- reactive({
    pos_vals <- metrics_summary()$positive_values
    req(length(pos_vals) > 0)
    
    pos_df <- data.frame(residue = pos_vals)
    
    ggplot(pos_df, aes(x = residue)) +
      geom_density(
        fill = "#F6DCE3",
        color = "#2F7F7B",
        linewidth = 0.9,
        alpha = 0.85
      ) +
      geom_rug(color = "#2F7F7B", alpha = 0.6) +
      labs(
        title = paste("Positive-Residue Density (> 0 µg/part) -", input$selected_product),
        x = "Residue (µg/part)",
        y = "Density"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        plot.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.background = element_rect(fill = "#FFF8EE", color = NA),
        panel.grid.minor = element_blank(),
        text = element_text(color = "#2F7F7B"),
        axis.text = element_text(color = "#2F7F7B"),
        axis.title = element_text(color = "#2F7F7B", face = "bold"),
        plot.title = element_text(color = "#2F7F7B", face = "bold")
      )
  })
  
  output$timeseries_plot <- renderPlot({
    build_timeseries_plot()
  })
  
  output$density_plot <- renderPlot({
    build_density_plot()
  })
  
# Inspect the single closest point to a user click on time series plot
  output$clicked_point_table <- renderTable({
    df <- active_series_df()
    req(nrow(df) > 0, !is.null(input$plot_click))
    
    pts <- nearPoints(
      df = df,
      coordinfo = input$plot_click,
      xvar = "date",
      yvar = "residue",
      threshold = 12,
      maxpoints = 1
    )
    
    if (nrow(pts) == 0) {
      return(data.frame(Message = "Please click directly on a point."))
    }
    
    data.frame(
      Date = as.character(pts$date),
      Product = input$selected_product,
      'Residue (µg/part)' = pts$residue,
      Flagged = pts$flagged,
      'Data Row' = pts$.data_row,
      check.names = FALSE
    )
  })
 
# Display all flagged rows with a flag reason for user ease 
  # List all currently flagged rows along with human-readable trigger reasons.
  # Evaluate classify_flag_reasons() on the full chronological series (df$residue)
  # rather than flagged_df$residue so consecutive-run detection respects actual
  # observation order instead of compressing separated flagged points together.
  output$flagged_points_ui <- renderUI({
    df <- active_series_df()
    flag_mask <- isTRUE_vec(df$flagged)
    flagged_df <- df[flag_mask, , drop = FALSE]
    
    if (nrow(flagged_df) == 0) {
      return(p("No flagged points in the current selection."))
    }
    
    all_reasons <- classify_flag_reasons(
      values = df$residue,
      run_threshold = input$run_threshold,
      run_length = input$run_length,
      single_threshold = input$single_threshold
    )
    reasons <- all_reasons[flag_mask]
    
    flagged_view <- data.frame(
      Date = as.character(flagged_df$date),
      "Residue (µg/part)" = flagged_df$residue,
      "Flag Reason" = reasons,
      "Data Row" = flagged_df$.data_row,
      check.names = FALSE
    )
    
    tagList(
      h4(sprintf("Flagged Points (%d)", nrow(flagged_df))),
      renderTable({
        flagged_view
      })
    )
    
    # Allow analysts to select flagged original data rows to exclude from active
    # analysis, or restore previously removed rows without reloading the CSV.
    removed_current <- intersect(removed_rows(), df$.data_row)
    
    tagList(
      h4(sprintf("Flagged Points (%d)", nrow(flagged_df))),
      renderTable({
        flagged_view
      }),
      selectInput(
        inputId = "rows_to_remove",
        label = "Select Flagged Data Row(s) to Remove",
        choices = stats::setNames(
          flagged_df$.data_row,
          sprintf("Row %d (%s: %.2f µg/part)", flagged_df$.data_row, as.character(flagged_df$date), flagged_df$residue)
        ),
        multiple = TRUE
      ),
      actionButton(
        inputId = "remove_selected_rows",
        label = "Remove Selected Rows",
        class = "btn-sunshine"
      ),
      if (length(removed_current) > 0) {
        tagList(
          br(), br(),
          p(sprintf("Currently excluded data rows: %s", paste(removed_current, collapse = ", "))),
          actionButton(
            inputId = "restore_removed_rows",
            label = "Restore All Removed Rows"
          )
        )
      }
    )
  })
  
# Download handlers reuse reactive plot builders and write 300-DPI PNG files  
  output$dl_timeseries_png <- downloadHandler(
    filename = function() {
      prod_slug <- gsub("[^A-Za-z0-9_-]+", "_", input$selected_product %||% "all")
      sprintf("timeseries_%s_%s.png", prod_slug, Sys.Date())
    },
    content = function(file) {
      p <- build_timeseries_plot()
      ggplot2::ggsave(
        filename = file,
        plot = p,
        width = 9,
        height = 4.5,
        dpi = 300,
        bg = "#FFFFFF"
      )
    }
  )
  
  output$dl_density_png <- downloadHandler(
    filename = function() {
      prod_slug <- gsub("[^A-Za-z0-9_-]+", "_", input$selected_product %||% "all")
      sprintf("density_%s_%s.png", prod_slug, Sys.Date())
    },
    content = function(file) {
      p <- build_density_plot()
      ggplot2::ggsave(
        filename = file,
        plot = p,
        width = 8,
        height = 4.2,
        dpi = 300,
        bg = "#FFFFFF"
      )
    }
  )
  # Append newly chosen flagged data rows to removed_rows() while keeping
  # integer types and avoiding duplicate entries.
  observeEvent(input$remove_selected_rows, {
    req(input$rows_to_remove)
    ids <- as.integer(input$rows_to_remove)
    removed_rows(unique(c(removed_rows(), ids)))
  })
  
  # Clear excluded rows so analysts can bring removed points back into the series.
  observeEvent(input$restore_removed_rows, {
    removed_rows(integer(0))
  })
}

shinyApp(ui = ui, server = server)
















