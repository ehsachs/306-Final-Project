# ==============================================================================
# PERSON B: QCEW COUNTY ANALYSIS (Standalone Test File)
# ==============================================================================

library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(scales)
library(broom)
library(ggridges)

# --- 1. DATA CLEANING & FEATURE ENGINEERING -----------------------------------

state_lookup <- tibble(
  state_fips = c(
    "01","02","04","05","06","08","09","10","11","12","13","15","16","17","18",
    "19","20","21","22","23","24","25","26","27","28","29","30","31","32","33",
    "34","35","36","37","38","39","40","41","42","44","45","46","47","48","49",
    "50","51","53","54","55","56"
  ),
  state_abbr = c(
    "AL","AK","AZ","AR","CA","CO","CT","DE","DC","FL","GA","HI","ID","IL","IN",
    "IA","KS","KY","LA","ME","MD","MA","MI","MN","MS","MO","MT","NE","NV","NH",
    "NJ","NM","NY","NC","ND","OH","OK","OR","PA","RI","SC","SD","TN","TX","UT",
    "VT","VA","WA","WV","WI","WY"
  ),
  region = c(
    "South","West","West","South","West","West","Northeast","South","South","South","South","West","West","Midwest","Midwest",
    "Midwest","Midwest","South","South","Northeast","South","Northeast","Midwest","Midwest","South","Midwest","West","Midwest","West","Northeast",
    "Northeast","West","Northeast","South","Midwest","Midwest","South","West","Northeast","Northeast","South","Midwest","South","South","West",
    "Northeast","South","West","South","Midwest","West"
  )
)

qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(area_fips = col_character(),
                   industry_code = col_character(),
                   .default = col_guess()),
  show_col_types = FALSE
)

qcew_clean <- qcew_raw |>
  filter(
    !str_detect(area_fips, "(000|999)$"),
    str_sub(area_fips, 1, 2) <= "56",
    industry_label != "Total_All_Industries",
    annual_avg_wkly_wage > 0,
    annual_avg_estabs > 0,
    annual_avg_emplvl > 0
  ) |>
  mutate(
    state_fips = str_sub(area_fips, 1, 2),
    industry_clean = str_replace_all(industry_label, "_", " "),
    workers_per_estab = annual_avg_emplvl / annual_avg_estabs
  ) |>
  left_join(state_lookup, by = "state_fips")

filter_choices <- sort(unique(qcew_clean$industry_clean))

# Task 3: Weighted vs Unweighted Table
wtd_table <- qcew_clean |>
  group_by(industry_clean) |>
  summarise(
    n_counties        = n(),
    unweighted_median = median(annual_avg_wkly_wage, na.rm = TRUE),
    weighted_avg      = sum(total_annual_wages, na.rm = TRUE) /
      (52 * sum(annual_avg_emplvl, na.rm = TRUE)),
    gap_pct           = 100 * (weighted_avg / unweighted_median - 1),
    .groups = "drop"
  ) |>
  arrange(desc(gap_pct))

# --- 2. MODEL BUILDING (Runs Once) --------------------------------------------

wage_lm     <- lm(annual_avg_wkly_wage ~ annual_avg_estabs +
                    workers_per_estab + industry_clean,
                  data = qcew_clean)
wage_tidy   <- broom::tidy(wage_lm)
wage_glance <- broom::glance(wage_lm)

# --- 3. USER INTERFACE --------------------------------------------------------

ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "Person B: QCEW", titleWidth = 260),
  
  dashboardSidebar(
    width = 260,
    sidebarMenu(
      menuItem("Charts & Task 3", tabName = "charts", icon = icon("chart-bar")),
      menuItem("Model & Predictor", tabName = "model", icon = icon("calculator"))
    ),
    
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(style = "padding: 15px;",
          selectInput("b_industry", "Industries (violin):",
                      choices = filter_choices, selected = filter_choices[1:3], multiple = TRUE),
          selectInput("b_state", "States (ridgeline):",
                      choices = sort(unique(qcew_clean$state_abbr)),
                      selected = c("CA","TX","NY","FL","OH"), multiple = TRUE),
          selectInput("b_industry_scatter", "Industry (scatter):",
                      choices = filter_choices, selected = filter_choices[1]),
          sliderInput("b_min_emp", "Min county employment:",
                      min = 0, max = 50000, value = 1000, step = 500)
      )
    )
  ),
  
  dashboardBody(
    tabItems(
      tabItem(tabName = "charts",
              h3("Task 3: Weighted vs Unweighted"),
              tableOutput("task3_table"),
              hr(),
              fluidRow(
                box(title = "Chart 1: Violin + Boxplot", width = 6, plotOutput("chart_1", height = 300)),
                box(title = "Chart 5: Scatter / Bubble", width = 6, plotOutput("chart_5", height = 300))
              ),
              fluidRow(
                box(title = "Chart 6: Ridgeline Plot", width = 12, plotOutput("chart_6", height = 350))
              )
      ),
      
      tabItem(tabName = "model",
              h3("Task 5B: Regression Model"),
              fluidRow(
                valueBoxOutput("kpi_r2", width = 4),
                valueBoxOutput("kpi_n", width = 4),
                valueBoxOutput("kpi_fstat", width = 4)
              ),
              fluidRow(
                box(title = "Enter Values for Prediction", width = 4,
                    selectInput("pred_industry", "Industry:", choices = filter_choices),
                    numericInput("pred_estabs", "Establishments:", value = 200, min = 1),
                    sliderInput("pred_wpe", "Workers per Estab:", min = 2, max = 250, value = 25)
                ),
                box(title = "Live Prediction", width = 8,
                    plotOutput("pred_plot", height = 250),
                    tableOutput("pred_table")
                )
              ),
              fluidRow(
                box(title = "Coefficient Table", width = 12, tableOutput("lm_coef_table"))
              ),
              fluidRow(
                box(title = "Trend Plot", width = 6, plotOutput("lm_trend_plot", height = 300)),
                box(title = "Residuals", width = 6, plotOutput("lm_resid_plot", height = 300))
              )
      )
    )
  )
)

# --- 4. SERVER ----------------------------------------------------------------

server <- function(input, output, session) {
  
  # Task 3 Table
  output$task3_table <- renderTable({
    wtd_table |>
      mutate(across(c(unweighted_median, weighted_avg), ~ scales::dollar(.x, accuracy = 1)),
             gap_pct = paste0(round(gap_pct, 1), "%"))
  }, striped = TRUE, width = "100%")
  
  # Chart 1: Violin
  output$chart_1 <- renderPlot({
    req(input$b_industry)
    qcew_clean |>
      filter(industry_clean %in% input$b_industry) |>
      ggplot(aes(x = industry_clean, y = annual_avg_wkly_wage, fill = industry_clean)) +
      geom_violin(alpha = 0.6) +
      geom_boxplot(width = 0.12, alpha = 0.4) +
      scale_y_log10(labels = scales::dollar_format()) +
      labs(title = "Wage distribution by industry", x = NULL, y = "Weekly wage (log)") +
      theme_minimal() + theme(legend.position = "none")
  })
  
  # Chart 5: Scatter
  output$chart_5 <- renderPlot({
    req(input$b_industry_scatter)
    qcew_clean |>
      filter(industry_clean == input$b_industry_scatter, annual_avg_emplvl >= input$b_min_emp) |>
      ggplot(aes(x = annual_avg_estabs, y = annual_avg_wkly_wage, color = region, size = annual_avg_emplvl)) +
      geom_point(alpha = 0.5) +
      scale_x_log10() + scale_y_log10(labels = scales::dollar_format()) +
      labs(title = "Businesses vs. Wage", x = "Establishments (log)", y = "Weekly wage (log)") +
      theme_minimal()
  })
  
  # Chart 6: Ridgeline
  output$chart_6 <- renderPlot({
    req(input$b_state)
    qcew_clean |>
      filter(state_abbr %in% input$b_state) |>
      ggplot(aes(x = annual_avg_wkly_wage, y = state_abbr, fill = state_abbr)) +
      ggridges::geom_density_ridges(alpha = 0.7, scale = 1.2) +
      scale_x_log10(labels = scales::dollar_format()) +
      labs(title = "Wage distributions across states", x = "Weekly wage (log)", y = NULL) +
      theme_minimal() + theme(legend.position = "none")
  })
  
  # Model KPIs
  output$kpi_r2    <- renderValueBox({ valueBox(sprintf("%.3f", wage_glance$adj.r.squared), "Adjusted R²", color = "light-blue") })
  output$kpi_n     <- renderValueBox({ valueBox(comma(wage_glance$nobs), "Sample Size (N)", color = "teal") })
  output$kpi_fstat <- renderValueBox({ valueBox(sprintf("F = %.1f", wage_glance$statistic), "F-Statistic", color = "green") })
  
  # Model Prediction
  pred_ci <- reactive({
    req(input$pred_industry, input$pred_estabs, input$pred_wpe)
    predict(wage_lm,
            newdata = tibble(
              annual_avg_estabs = input$pred_estabs,
              workers_per_estab = input$pred_wpe,
              industry_clean    = input$pred_industry
            ),
            interval = "confidence")
  })
  
  output$pred_table <- renderTable({
    ci <- pred_ci()
    tibble(Metric = c("Predicted", "Lower 95%", "Upper 95%"),
           Value = scales::dollar(ci[1, c("fit", "lwr", "upr")], accuracy = 1))
  })
  
  output$pred_plot <- renderPlot({
    ci <- pred_ci()
    qcew_clean |>
      filter(industry_clean == input$pred_industry) |>
      ggplot(aes(x = annual_avg_wkly_wage)) +
      geom_histogram(bins = 40, fill = "#93c5fd", color = "white") +
      geom_vline(xintercept = ci[1, "fit"], color = "red", linewidth = 1.1) +
      labs(title = paste("Prediction for", input$pred_industry), x = "Wage", y = "Count") +
      theme_minimal()
  })
  
  output$lm_coef_table <- renderTable({
    wage_tidy |> select(Term = term, Estimate = estimate, `p value` = p.value) |>
      mutate(across(c(Estimate, `p value`), ~ signif(.x, 3)))
  })
  
  output$lm_trend_plot <- renderPlot({
    qcew_clean |>
      ggplot(aes(x = annual_avg_estabs, y = annual_avg_wkly_wage)) +
      geom_point(alpha = 0.1) +
      geom_smooth(method = "lm", color = "red") +
      scale_x_log10() + scale_y_log10() + theme_minimal()
  })
  
  output$lm_resid_plot <- renderPlot({
    tibble(fitted = fitted(wage_lm), resid = residuals(wage_lm)) |>
      ggplot(aes(x = fitted, y = resid)) +
      geom_point(alpha = 0.1) +
      geom_hline(yintercept = 0, color = "red") + theme_minimal()
  })
}

shinyApp(ui, server)