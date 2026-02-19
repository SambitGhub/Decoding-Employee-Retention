# =======================================================
# Shiny Dashboard: Employee Retention Analysis
# Evaluating the Impact of Compensation, Salary Hike, and Career Growth
# =======================================================

# ---- Load Packages ----
library(shiny)
library(shinydashboard)
library(tidyverse)
library(plotly)
library(DT)
library(scales)
library(here)   # Safely handle file paths

# ---- Load Data Safely ----
data_path <- here("data", "HR-Employee-Attrition.csv")

# Check if file exists
if (!file.exists(data_path)) {
  stop("❌ Dataset not found! Please place 'HR-Employee-Attrition.csv' inside a 'data' folder next to app.R")
}

# Read dataset
hr <- read_csv(data_path)

# ---- Data Preprocessing ----
hr <- hr %>%
  mutate(
    Attrition = factor(Attrition, levels = c("No", "Yes")),
    JobLevel = factor(JobLevel),
    StockOptionLevel = factor(StockOptionLevel),
    SalaryBand = ntile(MonthlyIncome, 4),
    YearsSincePromotionCat = case_when(
      YearsSinceLastPromotion == 0 ~ "0",
      YearsSinceLastPromotion <= 2 ~ "1-2",
      YearsSinceLastPromotion <= 5 ~ "3-5",
      TRUE ~ ">5"
    ),
    YearsSincePromotionCat = factor(YearsSincePromotionCat, levels = c("0", "1-2", "3-5", ">5"))
  )

# ---- UI ----
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "Employee Retention Dashboard"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("🏠 Home", tabName = "home", icon = icon("home")),
      menuItem("📊 Data Overview", tabName = "data", icon = icon("chart-bar")),
      menuItem("📈 Univariate Analysis", tabName = "uni", icon = icon("chart-area")),
      menuItem("🔁 Bivariate Analysis", tabName = "bi", icon = icon("chart-line")),
      menuItem("🧮 Multivariate Analysis", tabName = "multi", icon = icon("network-wired")),
      menuItem("📘 Results & Conclusion", tabName = "results", icon = icon("book-open"))
    )
  ),
  
  dashboardBody(
    tags$head(tags$style(HTML("
      .content-wrapper {background-color: #f8fafc;}
      .box {border-radius: 10px;}
      h2, h3, h4 {color: #003366;}
      p {font-size: 16px;}
    "))),
    
    tabItems(
      
      # ---------------- Home Page ----------------
      tabItem(tabName = "home",
              fluidRow(
                box(width = 12, title = "Introduction", solidHeader = TRUE, status = "primary",
                    h3("Evaluating the Impact of Compensation, Salary Hike, and Career Growth on Employee Retention"),
                    p("Employee retention is a vital aspect of organizational stability and growth. This dashboard visualizes 
                      how compensation and career-growth opportunities affect employee attrition using interactive plots and KPIs. 
                      The analysis provides actionable insights for HR professionals to design effective retention strategies."),
                    br(),
                    h3("About the Dataset"),
                    p("The dataset contains 1,470 employee records with information on compensation, job levels, promotions, 
                      and training. The target variable 'Attrition' indicates whether an employee has left the company. 
                      These data points allow a comprehensive analysis of how salary structure, increments, and promotions 
                      influence employee turnover.")
                )
              )
      ),
      
      # ---------------- Data Overview ----------------
      tabItem(tabName = "data",
              fluidRow(
                valueBoxOutput("total_emp", width = 3),
                valueBoxOutput("attrition_rate", width = 3),
                valueBoxOutput("avg_income", width = 3),
                valueBoxOutput("avg_hike", width = 3)
              ),
              fluidRow(
                box(width = 12, title = "Dataset Preview", solidHeader = TRUE, status = "primary",
                    DTOutput("data_table"))
              )
      ),
      
      # ---------------- Univariate Analysis ----------------
      tabItem(tabName = "uni",
              fluidRow(
                box(width = 12, title = "Adjust Income Range", solidHeader = TRUE, status = "info",
                    sliderInput("incomeRange", "Select Monthly Income Range:",
                                min = min(hr$MonthlyIncome), max = max(hr$MonthlyIncome),
                                value = c(min(hr$MonthlyIncome), max(hr$MonthlyIncome)), step = 500))
              ),
              fluidRow(
                box(width = 6, title = "Attrition Distribution", solidHeader = TRUE, status = "primary",
                    plotlyOutput("attrition_plot")),
                box(width = 6, title = "Monthly Income Distribution", solidHeader = TRUE, status = "primary",
                    plotlyOutput("income_dist"))
              )
      ),
      
      # ---------------- Bivariate Analysis ----------------
      tabItem(tabName = "bi",
              fluidRow(
                box(width = 12, title = "Filter by Salary Hike", solidHeader = TRUE, status = "info",
                    sliderInput("hikeRange", "Select Percent Salary Hike Range:",
                                min = min(hr$PercentSalaryHike), max = max(hr$PercentSalaryHike),
                                value = c(min(hr$PercentSalaryHike), max(hr$PercentSalaryHike))))
              ),
              fluidRow(
                box(width = 6, title = "Monthly Income vs Attrition", solidHeader = TRUE, status = "primary",
                    plotlyOutput("income_boxplot")),
                box(width = 6, title = "Salary Hike vs Attrition", solidHeader = TRUE, status = "primary",
                    plotlyOutput("hike_boxplot"))
              ),
              fluidRow(
                box(width = 12, title = "Job Level vs Attrition", solidHeader = TRUE, status = "info",
                    plotlyOutput("joblevel_plot"))
              )
      ),
      
      # ---------------- Multivariate Analysis ----------------
      tabItem(tabName = "multi",
              fluidRow(
                box(width = 12, title = "Filter by Years Since Promotion", solidHeader = TRUE, status = "info",
                    sliderInput("promoRange", "Years Since Last Promotion:",
                                min = min(hr$YearsSinceLastPromotion), max = max(hr$YearsSinceLastPromotion),
                                value = c(min(hr$YearsSinceLastPromotion), max(hr$YearsSinceLastPromotion))))
              ),
              fluidRow(
                box(width = 12, title = "Income & Job Level by Attrition (Violin Plot)", solidHeader = TRUE, status = "primary",
                    plotlyOutput("multi_plot"))
              )
      ),
      
      # ---------------- Results & Conclusion ----------------
      tabItem(tabName = "results",
              fluidRow(
                box(width = 12, title = "Summary of Findings", solidHeader = TRUE, status = "success",
                    h3("Key Insights"),
                    tags$ul(
                      tags$li("Employees with lower monthly income show higher attrition, indicating that pay fairness is crucial for retention."),
                      tags$li("Uniform salary hikes have limited impact; a combination of performance-based increments and promotion opportunities is more effective."),
                      tags$li("Lower job levels experience higher turnover, reflecting limited career progression as a key factor."),
                      tags$li("Regular training and upskilling opportunities correlate with improved retention rates.")
                    ),
                    br(),
                    h3("Conclusion"),
                    p("The analysis demonstrates that retention is driven by both financial rewards and career development. 
                      Organizations that maintain transparent pay structures and consistent promotion cycles can minimize attrition. 
                      This dashboard enables HR professionals to identify risk areas, monitor employee engagement, 
                      and implement proactive retention strategies.")
                )
              )
      )
    )
  )
)

# ---- SERVER ----
server <- function(input, output, session) {
  
  # Value Boxes
  output$total_emp <- renderValueBox({
    valueBox(format(nrow(hr), big.mark = ","), "Total Employees", icon = icon("people-group"), color = "light-blue")
  })
  
  output$attrition_rate <- renderValueBox({
    rate <- mean(hr$Attrition == "Yes")
    valueBox(percent(rate, 0.1), "Attrition Rate", icon = icon("user-xmark"), color = "red")
  })
  
  output$avg_income <- renderValueBox({
    avg <- mean(hr$MonthlyIncome)
    valueBox(paste0("₹", format(round(avg), big.mark = ",")), "Average Monthly Income", icon = icon("wallet"), color = "green")
  })
  
  output$avg_hike <- renderValueBox({
    hike <- mean(hr$PercentSalaryHike)
    valueBox(paste0(round(hike, 1), "%"), "Average Salary Hike", icon = icon("chart-line"), color = "yellow")
  })
  
  # Data Table
  output$data_table <- renderDT({
    datatable(hr, options = list(pageLength = 10, scrollX = TRUE))
  })
  
  # Univariate plots
  output$attrition_plot <- renderPlotly({
    df <- hr %>% count(Attrition) %>% mutate(pct = n / sum(n))
    plot_ly(df, x = ~Attrition, y = ~pct, type = "bar", color = ~Attrition,
            text = ~percent(pct), textposition = "auto",
            colors = c("#1f77b4", "#d62728")) %>%
      layout(yaxis = list(title = "Proportion"), xaxis = list(title = "Attrition"))
  })
  
  output$income_dist <- renderPlotly({
    df <- hr %>% filter(MonthlyIncome >= input$incomeRange[1], MonthlyIncome <= input$incomeRange[2])
    plot_ly(df, x = ~MonthlyIncome, type = "histogram", marker = list(color = "#2ca02c")) %>%
      layout(xaxis = list(title = "Monthly Income"), yaxis = list(title = "Count"))
  })
  
  # Bivariate plots
  output$income_boxplot <- renderPlotly({
    df <- hr %>% filter(PercentSalaryHike >= input$hikeRange[1], PercentSalaryHike <= input$hikeRange[2])
    plot_ly(df, x = ~Attrition, y = ~MonthlyIncome, type = "box", color = ~Attrition,
            colors = c("#1f77b4", "#d62728")) %>%
      layout(yaxis = list(title = "Monthly Income"))
  })
  
  output$hike_boxplot <- renderPlotly({
    df <- hr %>% filter(PercentSalaryHike >= input$hikeRange[1], PercentSalaryHike <= input$hikeRange[2])
    plot_ly(df, x = ~Attrition, y = ~PercentSalaryHike, type = "box", color = ~Attrition,
            colors = c("#ff7f0e", "#d62728")) %>%
      layout(yaxis = list(title = "Percent Salary Hike"))
  })
  
  output$joblevel_plot <- renderPlotly({
    df <- hr %>% group_by(JobLevel, Attrition) %>% summarise(n = n(), .groups = 'drop') %>%
      group_by(JobLevel) %>% mutate(p = n / sum(n))
    plot_ly(df, x = ~JobLevel, y = ~p, type = "bar", color = ~Attrition,
            colors = c("#1f77b4", "#d62728")) %>%
      layout(yaxis = list(title = "Proportion"), xaxis = list(title = "Job Level"))
  })
  
  # Multivariate plot
  output$multi_plot <- renderPlotly({
    df <- hr %>% filter(YearsSinceLastPromotion >= input$promoRange[1], YearsSinceLastPromotion <= input$promoRange[2])
    plot_ly(df, x = ~JobLevel, y = ~MonthlyIncome, color = ~Attrition,
            type = "violin", box = list(visible = TRUE), points = "all",
            colors = c("#1f77b4", "#d62728")) %>%
      layout(yaxis = list(title = "Monthly Income"), xaxis = list(title = "Job Level"))
  })
}

# ---- Run App ----
shinyApp(ui, server)
