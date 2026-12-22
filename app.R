library(shiny)
library(tidyverse)
library(plotly)

dashboard_data <- read_csv("data/processed/dashboard_patient_year.csv") %>%
  filter(year >= 2000, year <= 2021)

benchmarks <- read_csv("data/processed/benchmarks.csv")

# for clean labels
metric_map <- tibble(
  metric_label = c("BP Control", "A1C Poor Control", "Obesity", "Elevated PHQ"),
  variable = c("bp_controlled", "a1c_poor_control", "obese", "elevated_phq")
)

# reusable year slider
year_slider <- sliderInput(
  inputId = "year_range",
  label = "Year range",
  min = min(dashboard_data$year, na.rm = TRUE),
  max = max(dashboard_data$year, na.rm = TRUE),
  value = c(
    min(dashboard_data$year, na.rm = TRUE),
    max(dashboard_data$year, na.rm = TRUE)
  ),
  step = 1,
  sep = ""
)

ui <- fluidPage(
  titlePanel("Synthetic EHR Quality Dashboard"),
  
  tabsetPanel(
    
    # Overview tab
    tabPanel(
      "Overview",
      sidebarLayout(
        sidebarPanel(
          year_slider
        ),
        mainPanel(
          h3("Dashboard Overview"),
          textOutput("overview_text"),
          br(),
          
          fluidRow(
            column(3, h4("BP Control"), textOutput("bp_overview")),
            column(3, h4("A1C Poor Control"), textOutput("a1c_overview")),
            column(3, h4("Obesity"), textOutput("obesity_overview")),
            column(3, h4("Elevated PHQ"), textOutput("phq_overview"))
          ),
          
          br(),
          p("Note: Higher BP control is better, while higher A1C poor control, obesity, and elevated PHQ indicate greater clinical burden.")
        )
      )
    ),
    
    # Trends tab
    tabPanel(
      "Trends",
      sidebarLayout(
        sidebarPanel(
          year_slider,
          
          selectInput(
            inputId = "trend_metric",
            label = "Choose metric",
            choices = metric_map$metric_label,
            selected = "BP Control"
          )
        ),
        mainPanel(
          p("Rates are calculated among patient-years with available data for the selected metric. Years with fewer than 10 available observations are excluded."),
          plotlyOutput("trend_plot")
        )
      )
    ),
    
    # demographics tab
    tabPanel(
      "Demographics",
      sidebarLayout(
        sidebarPanel(
          year_slider,
          
          selectInput(
            inputId = "demo_metric",
            label = "Choose metric",
            choices = metric_map$metric_label,
            selected = "BP Control"
          ),
          
          selectInput(
            inputId = "demo_group",
            label = "Compare by",
            choices = c(
              "Race" = "race",
              "Ethnicity" = "ethnicity",
              "Gender" = "gender",
              "Age group" = "age_group"
            ),
            selected = "race"
          )
        ),
        mainPanel(
          h3("Demographic Comparisons"),
          p("Rates are calculated among patient-years with available data for the selected metric. Groups with fewer than 10 available observations are excluded."),
          plotlyOutput("demo_plot")
        )
      )
    ),
    
    # benchmarks tab
    tabPanel(
      "Benchmarks",
      sidebarLayout(
        sidebarPanel(
          year_slider,
          
          selectInput(
            inputId = "benchmark_metric",
            label = "Choose metric",
            choices = metric_map$metric_label,
            selected = "BP Control"
          )
        ),
        mainPanel(
          h3("Benchmark Comparison"),
          p("Benchmarks are included for context only. Because the dashboard uses synthetic EHR data, comparisons should be interpreted as a demonstration of benchmarking workflow rather than real clinic performance."),
          plotlyOutput("benchmark_plot")
        )
      )
    ),
    
    # methods tab
    tabPanel(
      "Methods",
      h3("Methods and Limitations"),
      p("This dashboard uses synthetic EHR-style data generated from Synthea."),
      p("The unit of analysis is the patient-year. Active patient-years are defined using encounter records."),
      
      h4("Metric Definitions"),
      tags$ul(
        tags$li("BP Control: systolic blood pressure < 130 mmHg and diastolic blood pressure < 80 mmHg."),
        tags$li("A1C Poor Control: hemoglobin A1C > 9%."),
        tags$li("Obesity: body mass index (BMI) >= 30."),
        tags$li("Elevated PHQ: PHQ-9 score >= 10 or PHQ-2 score >= 3.")
      ),
      
      h4("Benchmark Notes"),
      tags$ul(
        tags$li("BP Control is a higher-is-better measure."),
        tags$li("A1C Poor Control, Obesity, and Elevated PHQ are lower-is-better measures."),
        tags$li("Benchmarks come from national public health sources and are included for context only.")
      ),
      
      h4("Limitations"),
      p("Because the data are synthetic, results should be interpreted as a demonstration of dashboarding and analytic workflow skills rather than real clinical outcomes."),
      p("Reference: Walonoski et al. (2018), Journal of the American Medical Informatics Association.")
    )
  )
)

server <- function(input, output) {
  
  # filter data by year range
  filtered_data <- reactive({
    dashboard_data %>%
      filter(
        year >= input$year_range[1],
        year <= input$year_range[2]
      )
  })
  
  # overview page text
  output$overview_text <- renderText({
    data <- filtered_data()
    
    paste0(
      "The filtered dataset includes ",
      n_distinct(data$patient_id),
      " unique patients across ",
      nrow(data),
      " active patient-years from ",
      min(data$year, na.rm = TRUE),
      " to ",
      max(data$year, na.rm = TRUE),
      "."
    )
  })
  
  # overview metric summaries
  output$bp_overview <- renderText({
    data <- filtered_data()
    rate <- mean(data$bp_controlled, na.rm = TRUE) * 100
    n <- sum(!is.na(data$bp_controlled))
    paste0(round(rate, 1), "% (n = ", n, ")")
  })
  
  output$a1c_overview <- renderText({
    data <- filtered_data()
    rate <- mean(data$a1c_poor_control, na.rm = TRUE) * 100
    n <- sum(!is.na(data$a1c_poor_control))
    paste0(round(rate, 1), "% (n = ", n, ")")
  })
  
  output$obesity_overview <- renderText({
    data <- filtered_data()
    rate <- mean(data$obese, na.rm = TRUE) * 100
    n <- sum(!is.na(data$obese))
    paste0(round(rate, 1), "% (n = ", n, ")")
  })
  
  output$phq_overview <- renderText({
    data <- filtered_data()
    rate <- mean(data$elevated_phq, na.rm = TRUE) * 100
    n <- sum(!is.na(data$elevated_phq))
    paste0(round(rate, 1), "% (n = ", n, ")")
  })
  
  # trend metric selection
  selected_metric_var <- reactive({
    metric_map %>%
      filter(metric_label == input$trend_metric) %>%
      pull(variable)
  })
  
  # trend plot
  output$trend_plot <- renderPlotly({
    
    metric_var <- selected_metric_var()
    
    trend_data <- filtered_data() %>%
      group_by(year) %>%
      summarise(
        rate = mean(.data[[metric_var]], na.rm = TRUE) * 100,
        n_available = sum(!is.na(.data[[metric_var]])),
        .groups = "drop"
      ) %>%
      filter(n_available >= 10) %>%
      mutate(
        hover_text = paste0(
          "Year: ", year,
          "<br>", input$trend_metric, ": ", round(rate, 1), "%",
          "<br>Available patients: ", n_available
        )
      )
    
    plot_ly(
      data = trend_data,
      x = ~year,
      y = ~rate,
      type = "scatter",
      mode = "lines+markers",
      text = ~hover_text,
      hoverinfo = "text"
    ) %>%
      layout(
        title = paste(input$trend_metric, "Over Time"),
        xaxis = list(title = "Year"),
        yaxis = list(
          title = "Percent",
          range = c(0, 100)
        )
      )
  })
  
  # demographic metric selection
  selected_demo_var <- reactive({
    metric_map %>%
      filter(metric_label == input$demo_metric) %>%
      pull(variable)
  })
  
  # demographic comparison plot
  output$demo_plot <- renderPlotly({
    
    metric_var <- selected_demo_var()
    group_var <- input$demo_group
    
    demo_data <- filtered_data() %>%
      filter(!is.na(.data[[group_var]])) %>%
      group_by(group = .data[[group_var]]) %>%
      summarise(
        rate = mean(.data[[metric_var]], na.rm = TRUE) * 100,
        n_available = sum(!is.na(.data[[metric_var]])),
        .groups = "drop"
      ) %>%
      filter(n_available >= 10) %>%
      arrange(rate) %>%
      mutate(
        hover_text = paste0(
          input$demo_group, ": ", group,
          "<br>", input$demo_metric, ": ", round(rate, 1), "%",
          "<br>Available patients: ", n_available
        )
      )
    
    plot_ly(
      data = demo_data,
      x = ~rate,
      y = ~reorder(group, rate),
      type = "bar",
      orientation = "h",
      text = ~hover_text,
      hoverinfo = "text"
    ) %>%
      layout(
        title = paste(input$demo_metric, "by", input$demo_group),
        xaxis = list(
          title = "Percent",
          range = c(0, 100)
        ),
        yaxis = list(title = "")
      )
  })
  
  # benchmark metric selection
  selected_benchmark_var <- reactive({
    metric_map %>%
      filter(metric_label == input$benchmark_metric) %>%
      pull(variable)
  })
  
  # benchmark comparison plot
  output$benchmark_plot <- renderPlotly({
    
    metric_var <- selected_benchmark_var()
    
    synthetic_rate <- filtered_data() %>%
      summarise(
        rate = mean(.data[[metric_var]], na.rm = TRUE) * 100,
        n_available = sum(!is.na(.data[[metric_var]])),
        .groups = "drop"
      )
    
    benchmark_value <- benchmarks %>%
      filter(metric == input$benchmark_metric) %>%
      slice(1)
    
    plot_data <- tibble(
      source = c("Synthetic EHR dashboard", "Benchmark"),
      value = c(
        synthetic_rate$rate,
        benchmark_value$benchmark_value
      ),
      hover_text = c(
        paste0(
          "Source: Synthetic EHR dashboard",
          "<br>", input$benchmark_metric, ": ", round(synthetic_rate$rate, 1), "%",
          "<br>Available patients: ", synthetic_rate$n_available
        ),
        paste0(
          "Source: ", benchmark_value$benchmark_source,
          "<br>", input$benchmark_metric, ": ", benchmark_value$benchmark_value, "%",
          "<br>Geography: ", benchmark_value$geography,
          "<br>Year: ", benchmark_value$year
        )
      )
    )
    
    plot_ly(
      data = plot_data,
      x = ~source,
      y = ~value,
      type = "bar",
      text = ~hover_text,
      hoverinfo = "text"
    ) %>%
      layout(
        title = paste(input$benchmark_metric, ": Synthetic Dashboard vs Benchmark"),
        xaxis = list(title = ""),
        yaxis = list(
          title = "Percent",
          range = c(0, 100)
        )
      )
  })
}

shinyApp(ui, server)