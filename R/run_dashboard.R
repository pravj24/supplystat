#' Launch the supplystat interactive dashboard
#'
#' An interactive Shiny application to explore the mathematical forecasting and inventory
#' modeling functions included in the supplystat package, utilizing the built-in
#' \code{sku_demand} dataset or custom uploaded CSVs.
#'
#' @export
#' @import shiny
#' @import bslib
run_dashboard <- function() {
    if (!requireNamespace("shiny", quietly = TRUE) || !requireNamespace("bslib", quietly = TRUE)) {
        stop("Packages 'shiny' and 'bslib' are required for this dashboard. Please install them.")
    }

    app <- shiny::shinyApp(
        ui = shiny::fluidPage(
            theme = bslib::bs_theme(version = 5, bootswatch = "flatly", primary = "#6B48FF"),
            shiny::titlePanel("supplystat: Statistical Demand Forecasting & Optimization"),
            shiny::sidebarLayout(
                shiny::sidebarPanel(
                    shiny::h4("Data Source"),
                    shiny::fileInput("file_upload", "Upload Custom Dataset (CSV):",
                        accept = c(".csv", "text/csv"),
                        buttonLabel = "Browse...",
                        placeholder = "Default: sku_demand"
                    ),
                    shiny::helpText("CSV must contain columns: 'sku', 'week', 'quantity'."),
                    shiny::hr(),
                    shiny::h4("Parameters"),
                    shiny::uiOutput("sku_ui"),
                    shiny::br(),
                    shiny::sliderInput("horizon", "Forecast Horizon (wks):", min = 4, max = 24, value = 12),
                    shiny::helpText("How many weeks ahead the model predicts.", style = "font-size: 0.85em; color: #7f8c8d; margin-top: -10px; margin-bottom: 15px;"),
                    shiny::sliderInput("lead_time", "Lead Time (wks):", min = 1, max = 12, value = 3),
                    shiny::helpText("Delay between ordering stock and receiving it. Critical for safety buffer.", style = "font-size: 0.85em; color: #7f8c8d; margin-top: -10px; margin-bottom: 15px;"),
                    shiny::sliderInput("service_level", "Target Service Level:", min = 0.50, max = 0.99, value = 0.95, step = 0.01),
                    shiny::helpText("Desired probability of NOT running out of stock (e.g. 95%).", style = "font-size: 0.85em; color: #7f8c8d; margin-top: -10px; margin-bottom: 15px;"),
                    shiny::hr(),
                    shiny::h4("Computation"),
                    shiny::actionButton("run_cv", "Run Cross Validation (Takes Time)", class = "btn-secondary", width = "100%"),
                    shiny::helpText("Pressing this runs rigorous out-of-sample evaluation on the selected SKU.",
                        style = "margin-top: 10px; font-size: 0.9em; color: #7f8c8d;"
                    )
                ),
                shiny::mainPanel(
                    shiny::uiOutput("data_alert"),
                    shiny::tabsetPanel(
                        shiny::tabPanel("1. SKU Segmentation", shiny::plotOutput("plot_segments", height = "700px")),
                        shiny::tabPanel("2. Safety Stock Optimization", shiny::plotOutput("plot_safety", height = "700px")),
                        shiny::tabPanel("3. Demand Forecast", shiny::plotOutput("plot_forecast", height = "700px")),
                        shiny::tabPanel(
                            "4. Forecast Calibration (CV)",
                            shiny::br(),
                            shiny::plotOutput("plot_cv", height = "700px")
                        )
                    )
                )
            )
        ),
        server = function(input, output, session) {
            # 1: Global Reactive Dataset
            global_data <- shiny::reactive({
                if (is.null(input$file_upload)) {
                    return(supplystat::sku_demand)
                }
                df <- tryCatch(
                    {
                        utils::read.csv(input$file_upload$datapath, stringsAsFactors = FALSE)
                    },
                    error = function(e) NULL
                )

                if (is.null(df)) {
                    return(NULL)
                }

                req_cols <- c("sku", "week", "quantity")
                if (!all(req_cols %in% tolower(names(df)))) {
                    return(NULL)
                }

                # Enforce lowercase expected column names
                names(df) <- tolower(names(df))
                return(df)
            })

            # 2: Validation Alerts
            output$data_alert <- shiny::renderUI({
                df <- global_data()
                if (is.null(df) && !is.null(input$file_upload)) {
                    shiny::div(
                        class = "alert alert-danger",
                        "Invalid CSV Format! Ensure columns 'sku', 'week', 'quantity' exist.",
                        style = "margin-top: 15px;"
                    )
                } else if (!is.null(input$file_upload)) {
                    shiny::div(
                        class = "alert alert-success",
                        paste("Successfully loaded custom data:", nrow(df), "rows across", length(unique(df$sku)), "SKUs."),
                        style = "margin-top: 15px;"
                    )
                }
            })

            # 3: Dynamic SKU picker
            output$sku_ui <- shiny::renderUI({
                df <- global_data()
                if (is.null(df)) {
                    return(NULL)
                }
                skus <- unique(df$sku)
                shiny::selectInput("sku", "Select Target SKU:", choices = skus, selected = skus[1])
            })

            # Subset chosen SKU
            sku_data <- shiny::reactive({
                shiny::req(input$sku, global_data())
                df <- global_data()
                df[df$sku == input$sku, ]
            })

            # 4: Renders
            output$plot_forecast <- shiny::renderPlot({
                shiny::req(sku_data())
                if (nrow(sku_data()) < 10) {
                    return(NULL)
                }
                fc <- supplystat::demand_forecast(sku_data(), horizon = input$horizon)
                plot(fc, history = sku_data())
            })

            output$plot_safety <- shiny::renderPlot({
                shiny::req(sku_data())
                if (nrow(sku_data()) < 10) {
                    return(NULL)
                }
                ss <- supplystat::safety_stock(sku_data(), lead_time = input$lead_time, service_level = input$service_level)
                plot(ss)
            })

            output$plot_segments <- shiny::renderPlot({
                df <- global_data()
                shiny::req(df)
                if (length(unique(df$sku)) < 3) {
                    return(NULL)
                }
                seg <- supplystat::segment_skus(df)
                plot(seg)
            })

            # CV is expensive, run on button click only
            cv_result <- shiny::eventReactive(input$run_cv, {
                shiny::req(sku_data())
                if (nrow(sku_data()) < 20) {
                    return(NULL)
                }
                supplystat::cv_forecast_evaluate(sku_data(), n_folds = 5)
            })

            output$plot_cv <- shiny::renderPlot({
                res <- cv_result()
                shiny::req(res)
                plot(res)
            })
        }
    )

    shiny::runApp(app, display.mode = "normal")
}
