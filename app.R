#!/usr/bin/env Rscript
library(shiny)
library(ggplot2)
library(dplyr)
library(plotly)
library(DT)
library(shinythemes)

# Simple Shiny app to explore ggplot2::mpg interactively

ui <- fluidPage(
  theme = shinytheme("flatly"),
  titlePanel("Explore ggplot2::mpg"),
# add app description
  p("This Shiny app allows you to interactively explore the ggplot2::mpg dataset.
    You can filter the data by various attributes, customize the scatter plot,
    and download the filtered data or the generated plot."),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      selectInput(
        "manufacturer", "Manufacturer",
        choices = sort(unique(ggplot2::mpg$manufacturer)),
        selected = sort(unique(ggplot2::mpg$manufacturer)),
        multiple = TRUE
      ),
      selectInput(
        "model", "Model",
        choices = sort(unique(ggplot2::mpg$model)),
        selected = sort(unique(ggplot2::mpg$model)),
        multiple = TRUE
      ),
      sliderInput("year", "Year",
                  min = min(ggplot2::mpg$year), max = max(ggplot2::mpg$year),
                  value = c(min(ggplot2::mpg$year), max(ggplot2::mpg$year)), step = 1, sep = ""),
      checkboxGroupInput("cyl", "Cylinders",
                         choices = sort(unique(ggplot2::mpg$cyl)),
                         selected = unique(ggplot2::mpg$cyl)),
      selectInput("trans", "Transmission",
                  choices = c("(All)" = "__all__", unique(as.character(ggplot2::mpg$trans))),
                  selected = "__all__",
                  multiple = TRUE),

      hr(),
      selectInput("xvar", "X variable",
                  choices = c("displ","cty","hwy","year"), selected = "displ"),
      selectInput("yvar", "Y variable",
                  choices = c("hwy","cty","displ","year"), selected = "hwy"),
      selectInput("colorBy", "Color by",
                  choices = c("None" = "__none__",
                              "manufacturer","class","cyl","trans","drv"),
                  selected = "class"),
      selectInput("facet", "Facet by",
                  choices = c("None" = "__none__", "manufacturer","class","drv"),
                  selected = "__none__"),
      checkboxInput("smooth", "Show smoothing (geom_smooth)", value = FALSE),
      sliderInput("alpha", "Point alpha", min = 0.1, max = 1, value = 0.8),
      downloadButton("download_csv", "Download filtered CSV"),
      br(), br(),
      downloadButton("download_plot", "Download plot (PNG)")
    ),

    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel("Plot",
                 br(),
                 plotlyOutput("plotly_plot", height = "600px")
        ),
        tabPanel("Data",
                 br(),
                 DTOutput("table")
        ),
        tabPanel("Summary",
                 br(),
                 verbatimTextOutput("summary")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  # Normalize selectors when user picks the placeholder
  observeEvent(input$manufacturer, {
    if (identical(input$manufacturer, "__all__")) {
      updateSelectInput(session, "manufacturer",
                        selected = unique(as.character(ggplot2::mpg$manufacturer)))
    }
  })
  observeEvent(input$model, {
    if (identical(input$model, "__all__")) {
      updateSelectInput(session, "model",
                        selected = unique(as.character(ggplot2::mpg$model)))
    }
  })
  observeEvent(input$trans, {
    if ("__all__" %in% input$trans) {
      updateSelectInput(session, "trans",
                        selected = unique(as.character(ggplot2::mpg$trans)))
    }
  }, ignoreNULL = FALSE)

  observeEvent(input$manufacturer, {
    manu <- input$manufacturer
    if (is.null(manu) || length(manu) == 0) {
      model_choices <- sort(unique(ggplot2::mpg$model))
    } else {
      model_choices <- sort(unique(ggplot2::mpg$model[ggplot2::mpg$manufacturer %in% manu]))
    }
    # keep current selection if still valid, otherwise select all available models
    current_sel <- isolate(input$model)
    valid_sel <- intersect(current_sel, model_choices)
    new_sel <- if (length(valid_sel) > 0) valid_sel else model_choices
    updateSelectInput(session, "model", choices = model_choices, selected = new_sel)
  }, ignoreNULL = FALSE)

  filtered <- reactive({
    df <- ggplot2::mpg
    # manufacturer
    if (!is.null(input$manufacturer) && length(input$manufacturer) > 0) {
      df <- df %>% filter(manufacturer %in% input$manufacturer)
    }
    # model
    if (!is.null(input$model) && length(input$model) > 0) {
      df <- df %>% filter(model %in% input$model)
    }
    # year
    df <- df %>% filter(year >= input$year[1], year <= input$year[2])
    # cyl
    if (!is.null(input$cyl) && length(input$cyl) > 0) {
      df <- df %>% filter(cyl %in% input$cyl)
    }
    # trans
    if (!is.null(input$trans) && length(input$trans) > 0) {
      df <- df %>% filter(trans %in% input$trans)
    }
    df
  })

  build_plot <- reactive({
    df <- filtered()
    req(nrow(df) > 0)
    aes_args <- list(x = as.name(input$xvar), y = as.name(input$yvar))
    p <- ggplot(df, aes_string(x = input$xvar, y = input$yvar)) +
      geom_point(alpha = input$alpha)
    if (!identical(input$colorBy, "__none__")) {
      p <- ggplot(df, aes_string(x = input$xvar, y = input$yvar, color = input$colorBy)) +
        geom_point(alpha = input$alpha)
    }
    if (isTRUE(input$smooth)) {
      p <- p + geom_smooth(method = "lm", se = TRUE, color = "black", linetype = "dashed")
    }
    if (!identical(input$facet, "__none__")) {
      p <- p + facet_wrap(as.formula(paste("~", input$facet)), scales = "free")
    }
    p + theme_minimal() + labs(title = "mpg: interactive explorer")
  })

  output$plotly_plot <- renderPlotly({
    p <- build_plot()
    ggplotly(p, tooltip = c("x", "y", "color", "manufacturer", "model"))
  })

  output$table <- renderDT({
    datatable(filtered(), options = list(pageLength = 10, scrollX = TRUE))
  })

  output$summary <- renderPrint({
    df <- filtered()
    cat("Rows:", nrow(df), "\n")
    cat("Variables:\n")
    print(names(df))
    cat("\nNumeric summaries (selected vars):\n")
    print(summary(dplyr::select(df, where(is.numeric))))
  })

  output$download_csv <- downloadHandler(
    filename = function() {
      paste0("mpg-filtered-", Sys.Date(), ".csv")
    },
    content = function(file) {
      readr::write_csv(filtered(), file)
    }
  )

  output$download_plot <- downloadHandler(
    filename = function() {
      paste0("mpg-plot-", Sys.Date(), ".png")
    },
    content = function(file) {
      g <- build_plot()
      ggplot2::ggsave(file, plot = g, width = 10, height = 6, dpi = 150)
    }
  )
}

shinyApp(ui, server)
