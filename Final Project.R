#### Load the required packages ####
library(shiny)
library(shinydashboard)
library(DT)
library(dplyr)
library(plotly)
library(ggplot2)
library(DBI)
library(RMariaDB)
library(ggcorrplot)
library(scales)
library(tidygeocoder)
library(tidyr)





#### Load Freelancer Data ####
X<-"Paste your Password here"
Db <- dbConnect(RMariaDB::MariaDB(), user='root', password=X, dbname='Freelancer', host='localhost', port=3306)
df <- dbGetQuery(Db, "SELECT * FROM Freelancer_Info")

### Profit trend
# Read Data
df <- dbReadTable(Db, "Freelancer_Info") %>%
  mutate(Net_Profit = Earnings_USD * 0.85)

## payment method
# Data cleaning
df$Hourly_Rate <- as.numeric(df$Hourly_Rate)
df$Earnings_USD <- as.numeric(df$Earnings_USD)
df$Job_Success_Rate <- as.numeric(df$Job_Success_Rate)
df$Client_Rating <- as.numeric(df$Client_Rating)
df$Profit_Percent <- as.numeric(df$Profit_Percent)

### job completed
# Load freelancer data once
freelancer_data <- dbGetQuery(Db, "SELECT * FROM Freelancer_Info")

### Map 

# Geocode Client Regions
df_geo <- df %>%
  distinct(Client_Region) %>%
  filter(!is.na(Client_Region) & Client_Region != "") %>%
  geocode(address = Client_Region, method = "osm", lat = latitude, long = longitude)

# Prepare Map Data
df_map <- df %>%
  group_by(Client_Region) %>%
  summarise(Average_Earnings = mean(Earnings_USD, na.rm = TRUE),
            Client_Count = n(), .groups = "drop") %>%
  inner_join(df_geo, by = "Client_Region") %>%
  filter(!is.na(latitude), !is.na(longitude))

job_order <- c("Graphic Design", "Web Development", "App Development", "Customer Support",
               "Data Entry", "SEO", "Content Writing", "Digital Marketing")

#### Shiny UI Component ####
ui <- dashboardPage(
  dashboardHeader(
    title = span("🧑‍💻 Freelancer Earnings Dashboard", style = "font-size: 20px; font-weight: bold; color: white; display: block;"),
    titleWidth = 450,
    
    dropdownMenu(type = "notifications", badgeStatus = NULL, icon = icon("share-alt"),
                 notificationItem(
                   text = "Share via Email",
                   icon = icon("envelope"),
                   href = "mailto:someone@example.com"
                 ),
                 notificationItem(
                   text = "Copy Dashboard Link",
                   icon = icon("link"),
                   href = "#"
                 )
    ),
    
    dropdownMenu(type = "messages", badgeStatus = NULL, icon = icon("info-circle"),
                 messageItem(
                   from = "Dashboard Info",
                   message = "This dashboard is created in R using Shiny.",
                   icon = icon("info")
                 )
    ),
    
    dropdownMenu(type = "tasks", badgeStatus = NULL, icon = icon("bell"),
                 taskItem(
                   value = 100, color = "aqua",
                   "Visit the Help section for guidance."
                 )
    )
  ),
  
  dashboardSidebar(
    sidebarMenu(id = "sidebar",
                menuItem("Dataset", tabName = "data", icon = icon("database")),
                menuItem("Visualization", tabName = "viz", icon = icon("chart-line"),
                         menuSubItem("📊 Freelancer Insights", tabName = "dash1", icon = icon("chart-bar")),
                         menuSubItem("💼 Freelancer Performance", tabName = "dash2", icon = icon("chart-area"))
                ),
                menuItem("Client_Region and Profit Insights", tabName = "region", icon = icon("globe-asia"))
    )
  ),
  
  dashboardBody(
    tabItems(
      tabItem(
        tabName = "data",
        tabBox(id = "t1", width = 12,
               tabPanel("About", icon = icon("address-card"),
                        fluidRow(
                          column(width = 12,
                                 tags$video(src = "1.mp4",
                                            type = "video/mp4",
                                            autoplay = NA,
                                            loop = NA,
                                            muted = NA,
                                            width = "100%",
                                            style = "border-radius: 10px; box-shadow: 0 0 10px rgba(0,0,0,0.2);"),
                                 tags$br(), tags$br(),
                                 tags$p("This dashboard explores freelancer data from a MySQL database. ",
                                        "The dataset includes information about freelancers across various regions, ",
                                        "their job categories, payment methods, earnings, and employment status. ",
                                        "It provides insights into trends in remote freelance work, commonly used payment ",
                                        "platforms, and income distribution among freelancers.")
                          )
                        )
               ),
               tabPanel("Data", icon = icon("table"),
                        fluidRow(
                          column(width = 12,
                                 dataTableOutput("dataT")
                          )
                        )
               ),
               tabPanel("Structure", verbatimTextOutput("structure"), icon = icon("uncharted")),
               tabPanel("Summary Stats", verbatimTextOutput("summary"), icon = icon("chart-pie"))
        )
      ),
      
      tabItem(
        tabName = "dash1",
        tabBox(id = "dash1_box", width = 12,
               tabPanel("📈 Earnings & Financial Correlation",
                        fluidRow(
                          column(3,
                                 selectInput("platform_filter", "Select Platform:",
                                             choices = c("All", unique(df$Platform)),
                                             selected = "All",
                                             multiple = FALSE)
                          ),
                          valueBoxOutput("net_profit_earnings", width = 3),
                          valueBoxOutput("hourly_rate_earnings", width = 3),
                          valueBoxOutput("selected_info", width = 3)
                        ),
                        fluidRow(
                          box(width = 12, title = "🔥 Average Earnings Heatmap", status = "primary", solidHeader = TRUE,
                              plotlyOutput("heatmap", height = "400px")),
                          box(width = 12, title = "🔗 Correlogram", status = "info", solidHeader = TRUE,
                              plotlyOutput("correlogramPlot", height = "600px"))
                        )),
               tabPanel("💼 Platform Analysis",
                        fluidRow(
                          column(3,selectInput("job_category", "Job Category:",
                                               choices = c("All", unique(df$Job_Category)),
                                               selected = "All"),
                                 selectInput("experience_level", "Experience Level:",
                                             choices = c("All", unique(df$Experience_Level)),
                                             selected = "All")),
                          valueBoxOutput("avg_success_rate", width = 3),
                          valueBoxOutput("avg_rehire_rate_1", width = 3),
                          valueBoxOutput("selected_platform_box", width = 3)
                        ),
                        fluidRow(
                          box(title = "Average Hourly Rate by Platform (Treemap)", status = "primary", solidHeader = TRUE,
                              plotlyOutput("treemap", height = 400), width = 6),
                          box(title = "Count of Client Ratings by Platform (Area Chart)", status = "warning", solidHeader = TRUE,
                              plotlyOutput("clientRatingLine", height = 400), width = 6)
                        ),
                        fluidRow(
                          box(title = "Earnings Distribution by Platform (Violin Plot)", status = "info", solidHeader = TRUE,
                              plotlyOutput("violinPlot", height = 450), width = 12)
                        )),
               tabPanel("💳 Payment & Freelancer Overview",
                        fluidRow(
                          column(3,
                                 selectInput("job_cat", "Select Job Category:", choices = c("All", unique(df$Job_Category)), selected = "All"),
                                 actionButton("toggle_table", "Show/Hide Pivot Table")),
                          valueBoxOutput("kpi_profit",width = 3),
                          valueBoxOutput("kpi_success",width = 3),
                          valueBoxOutput("kpi_rating",width = 3)
                        ),
                        fluidRow(
                          box(plotlyOutput("donut_chart", height = "300px"), title = "Payment Method Distribution", width = 6, solidHeader = TRUE, status = "primary"),
                          box(plotlyOutput("area_chart", height = "300px"), title = "Avg Hourly Rate", width = 6, solidHeader = TRUE, status = "warning")
                        ),
                        fluidRow(
                          box(plotlyOutput("line_chart", height = "300px"), title = "Total Earnings", width = 12, solidHeader = TRUE, status = "danger")
                        ),
                        fluidRow(
                          box(DTOutput("pivot_table"), title = "Pivot Table", width = 12, solidHeader = TRUE, status = "info", collapsible = TRUE, collapsed = TRUE)
                        ))
        )
      ),
      
      tabItem(
        tabName = "dash2",
        tabBox(id = "dash2_box", width = 12,
               tabPanel("💰 Profit Trends",
                        fluidRow(
                          column(width = 12,
                                 box(title = "🎯 Hourly Rate vs Net Profit by Platform (Animated by Experience)",
                                     status = "warning", solidHeader = TRUE, width = 12, height = "550px",
                                     plotlyOutput("animated_dumbbell_plot", height = "480px"))
                          )
                        ),
                        fluidRow(
                          column(width = 12,
                                 box(title = "💹 Net Profit vs Earnings (Animated by Platform & Faceted by Project Type)",
                                     status = "success", solidHeader = TRUE, width = 12, height = "550px",
                                     plotlyOutput("animated_scatter", height = "480px"))
                          )
                          
                        )),
               tabPanel("🔁 Rehire & Job Success",
                        fluidRow(
                          column(3,
                                 selectInput("region_filter", "Client Region:",
                                             choices = c("All", sort(unique(df$Client_Region))), selected = "All")
                          ),
                          valueBoxOutput("net_profit", width = 3),
                          valueBoxOutput("job_success_rate", width = 3),
                          valueBoxOutput("hourly_rate", width = 3)
                        ),
                        
                        fluidRow(
                          column(width = 6,
                                 box(title = "📊 Sum of Earnings by Experience & Project", status = "primary", solidHeader = TRUE,
                                     width = 12, height = "480px", plotlyOutput("earningsBar", height = "420px"))
                          ),
                          column(width = 6,
                                 box(title = "🔄 Rehire Funnel by Job Category", status = "info", solidHeader = TRUE,
                                     width = 12, height = "480px", plotlyOutput("rehireFunnel", height = "420px"))
                          )
                        ),
                        
                        fluidRow(
                          column(width = 12,
                                 box(title = "📈 Rehire Rate by Platform and Experience", status = "success", solidHeader = TRUE,
                                     width = 12, height = "500px", plotlyOutput("rehirePlot", height = "460px"))
                          )
                        )),
               
               tabPanel("📦 Job Completed Overview",
                        fluidRow(
                          column(3,
                                 selectInput("platformFilter", "Filter by Platform:", 
                                             choices = c("All", unique(freelancer_data$Platform)), 
                                             selected = "All"),
                                 selectInput("lollipopCategory", "Lollipop Chart Group By:", 
                                             choices = c("Experience_Level", "Client_Region", "Job_Category"), 
                                             selected = "Experience_Level"))
                        ),
                        fluidRow(
                          box(width = 6, title = "📌 Job Completed by Category", status = "primary", solidHeader = TRUE,
                              plotlyOutput("lollipopPlot", height = "400px")
                          ),
                          box(width = 6, title = "💸 Bottom 10 Freelancers by Net Profit", status = "danger", solidHeader = TRUE,
                              plotlyOutput("lossBarChart", height = "400px")
                          )
                        )),
               
               tabPanel("📉Variation Insights",
                        fluidRow(
                          box(width = 4,
                              selectInput("group_var", "Group by (optional):",
                                          choices = NULL, selected = NULL)
                          ),
                          box(width = 12,
                              plotlyOutput("boxPlot", height = "800px")  # Changed to plotlyOutput for interactive plots
                          )
                        ))
        )
      ),
      tabItem(tabName = "region",
              fluidRow(
                column(3,
                       selectInput("platform_filter", "Platform:",
                                   choices = c("All", unique(df$Platform)), selected = "All")
                ),
                column(3,
                       selectInput("exp_filter", "Experience Level:",
                                   choices = c("All", unique(df$Experience_Level)), selected = "All")
                ),
                valueBoxOutput("avg_client_rating", width = 3),
                valueBoxOutput("avg_rehire_rate", width = 3)
              ),
              
              fluidRow(
                column(width = 6,
                       box(title = "🌍 Client Region Insights", status = "primary", solidHeader = TRUE,
                           width = 12, height = "480px", plotlyOutput("region_plot", height = "420px"))
                ),
                column(width = 6,
                       box(title = "📊 Job Category Distribution", status = "info", solidHeader = TRUE,
                           width = 12, height = "480px", plotlyOutput("job_category_bar", height = "420px"))
                )
              ),
              
              fluidRow(
                column(width = 6,
                       box(title = "💵 Net Profit by Payment & Experience", status = "warning", solidHeader = TRUE,
                           width = 12, height = "500px",
                           plotlyOutput("groupedBarPlot", height = "380px"),
                           tags$details(tags$summary("📄 Pivot Table"), DTOutput("pivotTable")))
                ),
                column(width = 6,
                       box(title = "🥧 Avg. Profit % by Job Category", status = "success", solidHeader = TRUE,
                           width = 12, height = "500px", plotlyOutput("profitPieChart", height = "460px"))
                )
              )
              
      )
    )
  )
)

#### Server Component ####
server <- function(input, output, session) {
  output$dataT <- renderDataTable(df, options = list(pageLength = 10, scrollX = TRUE))
  output$structure <- renderPrint({ str(df) })
  output$summary <- renderPrint({ summary(df) })
  
  ### correlation
  # Reactive value for the selection
  selected_app <- reactiveVal("Click a tile or cell to see details!")
  
  # Reactive data based on platform filter
  filtered_df_corr <- reactive({
    if (input$platform_filter == "All") return(df)
    df %>% filter(Platform == input$platform_filter)
  })
  
  
  # KPI cards with images
  output$net_profit_earnings <- renderValueBox({
    net_profit <- sum(filtered_df_corr()$Net_Profit, na.rm = TRUE)
    valueBox(
      paste0("$", formatC(net_profit, format = "f", big.mark = ",", digits = 0)),
      tagList(
        HTML('<img src="https://cdn-icons-png.flaticon.com/512/1252/1252739.png" height="50px" style="margin-bottom:10px;">'),
        "Net Profit"
      ),
      color = "green"
    )
  })
  
  
  output$hourly_rate_earnings <- renderValueBox({
    hourly <- mean(filtered_df_corr()$Hourly_Rate, na.rm = TRUE)
    valueBox(
      paste0("$", round(hourly, 2), "/hr"),
      tagList(
        HTML('<img src="https://cdn-icons-png.flaticon.com/512/138/138281.png" height="50px" style="margin-bottom:10px;">'),
        "Hourly Rate"
      ),
      color = "yellow"
    )
  })
  
  
  output$selected_info <- renderValueBox({
    valueBox(
      selected_app(),
      tagList(
        HTML('<img src="https://cdn-icons-png.flaticon.com/512/3602/3602123.png" height="50px" style="margin-bottom:10px;">'),
        "🔍 Selection Info"
      ),
      color = "purple"
    )
  })
  
  # Heatmap plot
  output$heatmap <- renderPlotly({
    df2 <- filtered_df_corr()
    df2$Job_Duration_Days <- as.integer(df2$Job_Duration_Days)
    df2$Duration_Bin <- cut(df2$Job_Duration_Days,
                            breaks = pretty(df2$Job_Duration_Days, n = 10),
                            include.lowest = TRUE)
    data <- df2 %>%
      group_by(Duration_Bin, Experience_Level) %>%
      summarise(Earnings = mean(Earnings_USD, na.rm = TRUE), .groups = 'drop')
    
    green_palette <- scale_fill_gradientn(
      colors = c("lightyellow", "lightblue", "seagreen"),
      name = "Avg Earnings (USD)",
      labels = comma
    )
    
    p <- ggplot(data, aes(x = Duration_Bin, y = Experience_Level, fill = Earnings)) +
      geom_tile(color = "white", linetype = "solid") +
      green_palette +
      theme_minimal(base_size = 10) +
      labs(
        x = "Job Duration (Days)",
        y = "Experience Level",
        title = "Average Earnings by Job Duration and Experience"
      ) +
      theme(
        axis.text.x = element_text(angle = 0, hjust = 1, face = "bold"),
        axis.text.y = element_text(face = "bold"),
        axis.title = element_text(face = "bold"),
        panel.grid = element_blank(),
        plot.title = element_text(size = 10, face = "bold", hjust = 0.5)
      )
    
    ggplotly(p, tooltip = c("x", "y", "fill"), source = "heatmap_src") %>%
      layout(margin = list(l = 80, r = 50, t = 80, b = 80))
  })
  
  # Correlogram plot
  output$correlogramPlot <- renderPlotly({
    num_df <- filtered_df_corr() %>% 
      select(Earnings_USD, Hourly_Rate, Job_Success_Rate, Client_Rating, Job_Duration_Days)
    corr <- round(cor(num_df, use = "complete.obs"), 2)
    g <- ggcorrplot(corr, lab = TRUE) + ggtitle("Correlogram")
    ggplotly(g, source = "corr_src")
  })
  
  # Observe clicks in heatmap
  observeEvent(event_data("plotly_click", source = "heatmap_src"), {
    ed <- event_data("plotly_click", source = "heatmap_src")
    if (!is.null(ed)) {
      clicked_x <- ed$x
      clicked_y <- ed$y
      selected_app(paste("Heatmap: Duration Bin =", clicked_x, ", Experience Level =", clicked_y))
    }
  })
  
  # Observe clicks in correlogram
  observeEvent(event_data("plotly_click", source = "corr_src"), {
    ed <- event_data("plotly_click", source = "corr_src")
    if (!is.null(ed)) {
      selected_app(paste("Correlogram: Var1 =", ed$x, ", Var2 =", ed$y))
    }
  })
  
  
  ### Platform analysis
  selected_platform <- reactiveVal(NULL)
  
  filtered_data_tree <- reactive({
    data <- df
    if (input$job_category != "All") data <- data %>% filter(Job_Category == input$job_category)
    if (input$experience_level != "All") data <- data %>% filter(Experience_Level == input$experience_level)
    if (!is.null(selected_platform())) data <- data %>% filter(Platform == selected_platform())
    data
  })
  
  output$avg_success_rate <- renderValueBox({
    data <- filtered_data_tree()
    val <- if(nrow(data) == 0) NA else round(mean(data$Job_Success_Rate, na.rm = TRUE), 2)
    valueBox(
      ifelse(is.na(val), "N/A", paste0(val, "%")),
      subtitle = "Average Job Success Rate",
      icon = icon("thumbs-up"),
      color = "green"
    )
  })
  
  output$avg_rehire_rate_1 <- renderValueBox({
    data <- filtered_data_tree()
    val <- if(nrow(data) == 0) NA else round(mean(data$Rehire_Rate, na.rm = TRUE), 2)
    valueBox(
      ifelse(is.na(val), "N/A", paste0(val, "%")),
      subtitle = "Average Rehire Rate",
      icon = icon("redo"),
      color = "yellow"
    )
  })
  
  output$selected_platform_box <- renderValueBox({
    platform <- selected_platform()
    valueBox(
      ifelse(is.null(platform), "All Platforms", platform),
      subtitle = "Filtered Platform",
      icon = icon("filter"),
      color = ifelse(is.null(platform), "blue", "purple")
    )
  })
  
  output$treemap <- renderPlotly({
    data <- filtered_data_tree()
    platform_avg <- data %>%
      group_by(Platform) %>%
      summarise(Avg_Hourly_Rate = mean(Hourly_Rate, na.rm = TRUE))
    
    plot_ly(
      data = platform_avg,
      type = "treemap",
      labels = ~Platform,
      parents = "",
      values = ~Avg_Hourly_Rate,
      marker = list(colors = c("#001f3f", "#0074D9", "#7FDBFF", "#39CCCC", "#3D9970")),
      source = "clickable"
    ) %>% layout(title = "Average Hourly Rate by Platform (Click to Filter)")
  })
  
  output$clientRatingLine <- renderPlotly({
    data <- filtered_data_tree()
    platform_order <- c("Upwork", "Toptal", "Fiverr", "Freelancer", "PeoplePerHour")
    
    client_counts <- data %>%
      group_by(Platform) %>%
      summarise(Client_Rating_Count = n()) %>%
      mutate(Platform = factor(Platform, levels = platform_order)) %>%
      arrange(Platform)
    
    plot_ly(
      data = client_counts,
      x = ~Platform,
      y = ~Client_Rating_Count,
      type = 'scatter',
      mode = 'lines+markers+text',
      fill = 'tozeroy',
      text = ~Client_Rating_Count,
      textposition = 'top center',
      textfont = list(size = 12, color = "black", family = "Arial", weight = "bold"),
      line = list(color = "#0074D9"),
      marker = list(size = 8, color = "#0074D9"),
      source = "clickable"
    ) %>%
      layout(
        title = ifelse(is.null(selected_platform()), "Count of Client Ratings by Platform", paste("Client Ratings for", selected_platform())),
        yaxis = list(
          title = "Client Rating Count",
          range = c(0, max(client_counts$Client_Rating_Count, na.rm = TRUE) + 70),
          dtick = 70
        ),
        xaxis = list(title = "Platform", automargin = TRUE),
        margin = list(l = 60, r = 60, b = 80, t = 60, pad = 10)
      )
  })
  
  output$violinPlot <- renderPlotly({
    data <- filtered_data_tree()
    plot_ly(
      data,
      y = ~Earnings_USD,
      x = ~Platform,
      type = 'violin',
      box = list(visible = TRUE),
      meanline = list(visible = TRUE),
      color = ~Platform,
      source = "clickable"
    ) %>%
      layout(
        title = ifelse(is.null(selected_platform()), "Earnings Distribution by Platform", paste("Earnings for", selected_platform())),
        yaxis = list(title = "Earnings (USD)"),
        xaxis = list(title = "Platform"),
        showlegend = FALSE
      )
  })
  
  observeEvent(event_data("plotly_click", source = "clickable"), {
    ed <- event_data("plotly_click", source = "clickable")
    if (!is.null(ed)) {
      clicked_platform <- ed$label %||% ed$x
      selected_platform(clicked_platform)
    }
  })
  
  ### Payment Method
  selected_payment <- reactiveVal(NULL)
  
  observeEvent(event_data("plotly_click", source = "donut"), {
    ed <- event_data("plotly_click", source = "donut")
    if (!is.null(ed)) {
      # Recalculate the data to get consistent order
      donut_data <- filtered_df_payment() %>% count(Payment_Method) %>%
        arrange(desc(n))  # match Plotly’s default ordering
      
      clicked_label <- donut_data$Payment_Method[ed$pointNumber + 1]
      
      isolate({
        if (!is.null(clicked_label) && selected_payment_method() == clicked_label) {
          selected_payment_method(NULL)
        } else {
          selected_payment_method(clicked_label)
        }
      })
    }
  })
  
  observeEvent(event_data("plotly_click", source = "area"), {
    ed <- event_data("plotly_click", source = "area")
    if (!is.null(ed$x)) {
      if (selected_payment() == ed$x) {
        selected_payment(NULL)
      } else {
        selected_payment(ed$x)
      }
    }
  })
  
  observeEvent(event_data("plotly_click", source = "line"), {
    ed <- event_data("plotly_click", source = "line")
    if (!is.null(ed$x)) {
      if (selected_payment() == ed$x) {
        selected_payment(NULL)
      } else {
        selected_payment(ed$x)
      }
    }
  })
  
  filtered_df_payment <- reactive({
    data <- df
    if (input$job_cat != "All") {
      data <- data %>% filter(Job_Category == input$job_cat)
    }
    if (!is.null(selected_payment())) {
      data <- data %>% filter(Payment_Method == selected_payment())
    }
    data
  })
  
  output$kpi_profit <- renderValueBox({
    valueBox(
      paste0(round(mean(filtered_df_payment()$Profit_Percent, na.rm = TRUE), 1), "%"),
      "Avg Profit %",
      icon = icon("dollar-sign"),
      color = "green"
    )
  })
  
  output$kpi_success <- renderValueBox({
    valueBox(
      paste0(round(mean(filtered_df_payment()$Job_Success_Rate, na.rm = TRUE), 1), "%"),
      "Avg Job Success",
      icon = icon("check-circle"),
      color = "aqua"
    )
  })
  
  output$kpi_rating <- renderValueBox({
    valueBox(
      round(mean(filtered_df_payment()$Client_Rating, na.rm = TRUE), 2),
      "Avg Client Rating",
      icon = icon("star"),
      color = "yellow"
    )
  })
  
  output$donut_chart <- renderPlotly({
    donut_data <- filtered_df_payment() %>% count(Payment_Method)
    plot_ly(
      donut_data,
      labels = ~Payment_Method,
      values = ~n,
      type = 'pie',
      hole = 0.5,
      source = "donut"
    ) %>% layout(showlegend = TRUE)
  })
  
  output$area_chart <- renderPlotly({
    avg_hourly <- filtered_df_payment() %>%
      group_by(Payment_Method) %>%
      summarise(Average_Hourly_Rate = mean(Hourly_Rate, na.rm = TRUE))
    
    plot_ly(
      avg_hourly,
      x = ~Payment_Method,
      y = ~Average_Hourly_Rate,
      type = 'scatter',
      mode = 'lines+markers+text',
      fill = 'tozeroy',
      text = ~round(Average_Hourly_Rate, 2),
      textposition = 'top center',
      line = list(color = "orange"),
      marker = list(color = "orange"),
      source = "area"
    ) %>%
      layout(
        yaxis = list(
          title = "Average Hourly Rate",
          dtick = 20,
          range = c(0, max(avg_hourly$Average_Hourly_Rate, na.rm = TRUE) + 20)
        ),
        xaxis = list(title = "Payment Method")
      )
  })
  
  output$line_chart <- renderPlotly({
    earnings_data <- filtered_df_payment() %>%
      group_by(Payment_Method) %>%
      summarise(Total_Earnings = sum(Earnings_USD, na.rm = TRUE))
    
    plot_ly(
      earnings_data,
      x = ~Payment_Method,
      y = ~Total_Earnings,
      type = 'scatter',
      mode = 'lines+markers+text',
      text = ~round(Total_Earnings, 0),
      textposition = 'top center',
      line = list(color = "red"),
      marker = list(color = "skyblue"),
      source = "line"
    )
  })
  
  output$pivot_table <- renderDT({
    filtered_df_payment() %>%
      group_by(Payment_Method, Job_Category) %>%
      summarise(Total_Earnings = sum(Earnings_USD, na.rm = TRUE)) %>%
      pivot_wider(names_from = Job_Category, values_from = Total_Earnings) %>%
      datatable(options = list(pageLength = 5))
  })
  
  ### Rehire rate
  
  selected_job_rehire <- reactiveVal(NULL)
  selected_exp_level_rehire <- reactiveVal(NULL)
  # Filter data based on selections
  filtered_data_rehire <- reactive({
    temp <- df
    if (input$region_filter != "All") temp <- temp %>% filter(Client_Region == input$region_filter)
    if (!is.null(selected_job_rehire())) temp <- temp %>% filter(Job_Category == selected_job_rehire())
    if (!is.null(selected_exp_level_rehire())) temp <- temp %>% filter(Experience_Level == selected_exp_level_rehire())
    temp
  })
  
  # KPI Cards
  output$net_profit <- renderValueBox({
    total <- sum(filtered_data_rehire()$Net_Profit, na.rm = TRUE)
    valueBox(
      paste0("$", formatC(total, format = "f", big.mark = ",", digits = 0)),
      tagList(HTML('<img src="https://cdn-icons-png.flaticon.com/512/3135/3135715.png" height="50px" style="margin-bottom:10px;">'), "Net Profit"),
      color = "purple"
    )
  })
  
  output$job_success_rate <- renderValueBox({
    avg <- mean(filtered_data_rehire()$Job_Success_Rate, na.rm = TRUE)
    valueBox(
      paste0(round(avg, 1), "%"),
      tagList(HTML('<img src="https://cdn-icons-png.flaticon.com/512/190/190411.png" height="50px" style="margin-bottom:10px;">'), "Job Success Rate"),
      color = "green"
    )
  })
  
  output$hourly_rate <- renderValueBox({
    avg <- mean(filtered_data_rehire()$Hourly_Rate, na.rm = TRUE)
    valueBox(
      paste0("$", round(avg, 1), "/hr"),
      tagList(HTML('<img src="https://cdn-icons-png.flaticon.com/512/138/138281.png" height="50px" style="margin-bottom:10px;">'), "Average Hourly Rate"),
      color = "orange"
    )
  })
  
  # Sum of Earnings Bar Chart
  output$earningsBar <- renderPlotly({
    data <- df
    if (input$region_filter != "All") data <- data %>% filter(Client_Region == input$region_filter)
    
    data <- data %>%
      group_by(Experience_Level, Project_Type) %>%
      summarise(Earnings = sum(Earnings_USD, na.rm = TRUE), .groups = "drop")
    
    data$Experience_Level <- factor(data$Experience_Level, levels = c("Beginner", "Intermediate", "Expert"))
    
    p <- plot_ly(
      data = data,
      x = ~Experience_Level,
      y = ~Earnings,
      color = ~Project_Type,
      colors = c("#001f3f", "#7FDBFF"),
      type = 'bar',
      text = ~round(Earnings, 1),
      textposition = 'outside',
      textfont = list(size = 12, color = "black", family = "Arial Black"),
      source = "bar"
    ) %>%
      layout(
        barmode = 'group',
        title = "Sum of Earnings by Experience Level and Project Type",
        yaxis = list(title = "Sum of Earnings (USD)"),
        xaxis = list(title = "Experience Level")
      )
    p
  })
  
  # Funnel Chart with axis labels, category order, and data label color black
  output$rehireFunnel <- renderPlotly({
    category_order <- c("Graphic Design", "App Development", "Customer Support",
                        "Web Development", "Data Entry", "SEO", "Content Writing", "Digital Marketing")
    
    data <- filtered_data_rehire() %>%
      group_by(Job_Category) %>%
      summarise(Rehire_Count = n(), .groups = "drop") %>%
      mutate(Job_Category = factor(Job_Category, levels = category_order)) %>%
      arrange(Job_Category)
    
    plot_ly(
      type = "funnel",
      y = data$Job_Category,
      x = data$Rehire_Count,
      textinfo = "value",
      marker = list(color = "#3D9970"),
      textfont = list(size = 12, color = "black", family = "Arial Black"),
      source = "funnel"
    ) %>%
      layout(
        title = "Rehire Funnel by Job Category",
        yaxis = list(title = "Job Category"),
        xaxis = list(title = "Rehire Count")
      )
  })
  
  # Grouped Bar Chart: Rehire Rate
  output$rehirePlot <- renderPlotly({
    data <- df
    if (input$region_filter != "All") data <- data %>% filter(Client_Region == input$region_filter)
    if (!is.null(selected_job_rehire())) data <- data %>% filter(Job_Category == selected_job_rehire())
    if (!is.null(selected_exp_level_rehire())) data <- data %>% filter(Experience_Level == selected_exp_level_rehire())
    
    data <- data %>%
      group_by(Platform, Experience_Level) %>%
      summarise(Rehire = mean(Rehire_Rate, na.rm = TRUE), .groups = "drop")
    
    p <- ggplot(data, aes(x = Platform, y = Rehire, fill = Experience_Level)) +
      geom_col(position = position_dodge(width = 0.9)) +
      geom_text(aes(label = round(Rehire, 1)),
                position = position_dodge(width = 0.9),
                vjust = -0.5,
                size = 3) +
      scale_fill_manual(values = c("Beginner" = "lightseagreen", "Intermediate" = "steelblue", "Expert" = "lightblue")) +
      labs(title = "Average Rehire Rate by Platform and Experience Level",
           x = "Platform", y = "Rehire Rate") +
      theme_minimal()
    
    ggplotly(p, source = "barChart")
  })
  
  # Click interactions for Funnel chart
  observeEvent(event_data("plotly_click", source = "funnel"), {
    ed <- event_data("plotly_click", source = "funnel")
    clicked <- ed$y
    selected_job_rehire(
      if (!is.null(selected_job_rehire()) && selected_job_rehire() == clicked) NULL else clicked
    )
  })
  
  
  # Click interactions for Earnings bar chart
  observeEvent(event_data("plotly_click", source = "bar"), {
    ed <- event_data("plotly_click", source = "bar")
    if (!is.null(ed) && !is.null(ed$x)) {
      exp_clicked <- ed$x  # ed$x contains Experience_Level (X axis)
      selected_exp_level_rehire(
        if (!is.null(selected_exp_level_rehire()) && selected_exp_level_rehire() == exp_clicked) NULL else exp_clicked
      )
    }
  })
  
  
  # Click interactions for Grouped bar chart
  observeEvent(event_data("plotly_click", source = "barChart"), {
    ed <- event_data("plotly_click", source = "barChart")
    if (!is.null(ed)) {
      exp_clicked <- ed$curveNumber %% 3 + 1
      exp_levels <- c("Beginner", "Intermediate", "Expert")
      selected_exp_level(if (!is.null(selected_exp_level_rehire()) && selected_exp_level() == exp_levels[exp_clicked]) NULL else exp_levels[exp_clicked])
    }
  })
  
  
  ### Job Completed
  
  # Reactive filtered data
  filtered_data_lollipop <- reactive({
    if (input$platformFilter == "All") {
      freelancer_data
    } else {
      freelancer_data %>% filter(Platform == input$platformFilter)
    }
  })
  
  # Lollipop Plot
  output$lollipopPlot <- renderPlotly({
    req(input$lollipopCategory)
    category <- sym(input$lollipopCategory)
    
    data <- filtered_data_lollipop() %>%
      group_by(!!category) %>%
      summarise(Job_Completed = sum(Job_Completed, na.rm = TRUE)) %>%
      rename(Category = 1)
    
    p <- ggplot(data, aes(y = reorder(Category, Job_Completed), x = Job_Completed, color = Job_Completed)) +
      geom_segment(aes(yend = Category, x = 0, xend = Job_Completed), color = "gray") +
      geom_point(size = 5) +
      scale_color_gradient(low = "#ADD8E6", high = "#FF4500", name = "Job Completed") +
      labs(
        title = paste("Job Completed by", input$lollipopCategory),
        x = "Job Completed",
        y = input$lollipopCategory
      ) +
      theme_minimal() +
      theme(legend.position = "right")
    
    ggplotly(p)
  })
  
  # Bottom 10 Freelancers by Net Profit
  output$lossBarChart <- renderPlotly({
    loss_data <- filtered_data_lollipop() %>%
      group_by(Freelancer_ID) %>%
      summarise(Net_Profit = sum(Net_Profit, na.rm = TRUE)) %>%
      arrange(Net_Profit) %>%
      slice_head(n = 10)
    
    plot_ly(
      data = loss_data,
      y = ~reorder(Freelancer_ID, Net_Profit),
      x = ~Net_Profit,
      type = 'bar',
      orientation = 'h',
      text = ~round(Net_Profit, 2),
      textposition = 'auto',
      marker = list(color = 'skyblue')
    ) %>%
      layout(
        title = "Bottom 10 Freelancers by Net Profit (Lowest Earners)",
        xaxis = list(title = "Net Profit (USD)"),
        yaxis = list(title = "Freelancer ID"),
        margin = list(l = 100)
      )
  })
  
  ### box plots
  
  # Remove unnecessary numeric variables
  exclude_vars <- c("Freelancer_ID", "Job_Duration_Days")
  numeric_vars <- names(df)[sapply(df, is.numeric) & !(names(df) %in% exclude_vars)]
  
  # Identify categorical columns for grouping
  cat_vars <- names(df)[sapply(df, is.character) | sapply(df, is.factor)]
  
  updateSelectInput(session, "group_var", choices = c("None", cat_vars), selected = "None")
  
  output$boxPlot <- renderPlotly({
    req(numeric_vars)
    
    # Use only first 6 numeric vars (3 rows x 2 plots)
    selected_vars <- head(numeric_vars, 9)
    colors <- scales::hue_pal()(length(selected_vars))
    
    plots <- list()
    
    for (i in seq_along(selected_vars)) {
      var <- selected_vars[i]
      
      p <- ggplot(df, aes_string(x = if (input$group_var != "None") input$group_var else "''", y = var)) +
        geom_boxplot(fill = colors[i], color = "black", outlier.color = "red") +
        labs(title = var, x = if (input$group_var != "None") input$group_var else "", y = var) +
        theme_minimal(base_size = 13) +
        theme(
          plot.title = element_text(hjust = 0.5),
          axis.text.x = element_text(angle = 13, hjust = 1)
        )
      
      plots[[i]] <- ggplotly(p) %>% layout(title = list(text = var, x = 0.5))
    }
    
    # Arrange in 3 rows x 2 columns interactive subplot
    subplot(plots, nrows = 3, margin = 0.05, shareX = FALSE, shareY = FALSE, titleX = TRUE, titleY = TRUE)
  })
  
  ### Map Chart
  
  selected_region <- reactiveVal(NULL)
  selected_job <- reactiveVal(NULL)
  selected_payment_method <- reactiveVal(NULL)
  
  platform_exp_data <- reactive({
    temp <- df
    if (input$platform_filter != "All") temp <- temp %>% filter(Platform == input$platform_filter)
    if (input$exp_filter != "All") temp <- temp %>% filter(Experience_Level == input$exp_filter)
    temp
  })
  
  filtered_data <- reactive({
    temp <- platform_exp_data()
    if (!is.null(selected_region())) temp <- temp %>% filter(Client_Region == selected_region())
    if (!is.null(selected_job())) temp <- temp %>% filter(Job_Category == selected_job())
    if (!is.null(selected_payment_method())) temp <- temp %>% filter(Payment_Method == selected_payment_method())
    temp
  })
  
  output$avg_client_rating <- renderValueBox({
    avg <- mean(filtered_data()$Client_Rating, na.rm = TRUE)
    valueBox(
      round(avg, 2),
      tagList(
        HTML('<img src="https://cdn-icons-png.flaticon.com/512/616/616490.png" height="50px" style="margin-bottom:10px;">'),
        "Avg. Client Rating"
      ),
      color = "yellow"
    )
  })
  
  output$avg_rehire_rate <- renderValueBox({
    avg <- mean(filtered_data()$Rehire_Rate, na.rm = TRUE)
    valueBox(
      paste0(round(avg, 1), "%"),
      tagList(
        HTML('<img src="https://cdn-icons-png.flaticon.com/512/709/709496.png" height="50px" style="margin-bottom:10px;">'),
        "Rehire Rate"
      ),
      color = "green"
    )
  })
  
  # Plotly Map
  output$region_plot <- renderPlotly({
    df_plot <- df_map %>%
      filter(!is.na(latitude), !is.na(longitude))
    
    plot_geo(df_plot, lat = ~latitude, lon = ~longitude) %>%
      add_markers(
        text = ~paste0("Region: ", Client_Region,
                       "<br>Clients: ", Client_Count,
                       "<br>Avg Earnings: $", round(Average_Earnings, 2)),
        size = ~Client_Count,
        color = ~Client_Count,
        colors = "Blues",
        marker = list(
          sizemode = "area",
          sizeref = 2. * max(df_plot$Client_Count, na.rm = TRUE) / (50^2),
          sizemin = 4,
          line = list(width = 1, color = "#444")
        )
      ) %>%
      layout(
        title = "🌍 Client Region Distribution",
        geo = list(
          showland = TRUE,
          landcolor = "rgb(240, 240, 240)",
          countrycolor = "rgb(204, 204, 204)",
          coastlinecolor = "rgb(204, 204, 204)",
          projection = list(type = 'natural earth')
        )
      )
  })
  
  observeEvent(event_data("plotly_click"), {
    ed <- event_data("plotly_click")
    if (!is.null(ed)) {
      clicked_region <- df_map$Client_Region[ed$pointNumber + 1]
      selected_region(if (!is.null(selected_region()) && selected_region() == clicked_region) NULL else clicked_region)
    }
  })
  
  # Bar Chart
  output$job_category_bar <- renderPlotly({
    df_cat <- filtered_data() %>%
      count(Job_Category) %>%
      complete(Job_Category = job_order, fill = list(n = 0)) %>%
      mutate(Job_Category = factor(Job_Category, levels = job_order)) %>%
      arrange(Job_Category)
    
    plot_ly(df_cat, x = ~Job_Category, y = ~n, type = "bar",
            marker = list(color = ifelse(df_cat$Job_Category == selected_job(), "darkorange", "lightseagreen")),
            text = ~n, textposition = 'outside',
            hovertext = ~paste("Category:", Job_Category, "<br>Count:", n),
            source = "bar") %>%
      layout(title = if (!is.null(selected_region())) paste("Jobs in", selected_region()) else "Job Categories",
             xaxis = list(title = "Job Category"),
             yaxis = list(title = "Count"),
             hovermode = 'closest')
  })
  
  observeEvent(event_data("plotly_click", source = "bar"), {
    ed <- event_data("plotly_click", source = "bar")
    clicked <- ed$x
    selected_job(if (!is.null(selected_job()) && selected_job() == clicked) NULL else clicked)
  })
  
  # Grouped Bar
  agg_bars <- reactive({
    filtered_data() %>%
      group_by(Payment_Method, Experience_Level) %>%
      summarise(Net_Profit = sum(Net_Profit, na.rm = TRUE), .groups = "drop")
  })
  
  output$groupedBarPlot <- renderPlotly({
    data <- agg_bars()
    plot_ly(data = data, x = ~Payment_Method, y = ~Net_Profit,
            color = ~Experience_Level, type = 'bar',
            text = ~round(Net_Profit, 2), textposition = 'outside',
            hovertext = ~paste("Payment:", Payment_Method, "<br>Experience:", Experience_Level,
                               "<br>Net Profit: $", round(Net_Profit, 2)),
            source = "barChart") %>%
      layout(barmode = "group",
             title = if (is.null(selected_job())) "All Job Categories" else paste("Filtered by", selected_job()),
             xaxis = list(title = "Payment Method"),
             yaxis = list(title = "Net Profit (USD)"))
  })
  
  observeEvent(event_data("plotly_click", source = "barChart"), {
    ed <- event_data("plotly_click", source = "barChart")
    clicked <- agg_bars()$Payment_Method[ed$pointNumber + 1]
    selected_payment_method(if (!is.null(selected_payment_method()) && selected_payment_method() == clicked) NULL else clicked)
  })
  
  # Pie Chart
  agg_pie <- reactive({
    filtered_data() %>%
      group_by(Job_Category) %>%
      summarise(Avg_Profit_Pct = mean(Profit_Percentage, na.rm = TRUE), .groups = "drop")
  })
  
  output$profitPieChart <- renderPlotly({
    data <- agg_pie()
    plot_ly(data = data,
            labels = ~Job_Category,
            values = ~Avg_Profit_Pct,
            type = 'pie',
            textinfo = 'label+percent',
            marker = list(colors = ifelse(data$Job_Category == selected_job(), "#FFD700", "#1f77b4")),
            source = "pieChart") %>%
      layout(title = if (is.null(selected_payment_method())) "All Payment Methods" else paste("Filtered by", selected_payment_method()))
  })
  
  observeEvent(event_data("plotly_click", source = "pieChart"), {
    ed <- event_data("plotly_click", source = "pieChart")
    clicked <- agg_pie()$Job_Category[ed$pointNumber + 1]
    selected_job(if (!is.null(selected_job()) && selected_job() == clicked) NULL else clicked)
  })
  
  output$pivotTable <- renderDT({
    data <- agg_bars() %>%
      pivot_wider(names_from = Experience_Level, values_from = Net_Profit)
    datatable(data, rownames = FALSE, options = list(pageLength = 5, searching = FALSE))
  })
  
  ### Profit trend
  # Animated Scatter Plot
  output$animated_scatter <- renderPlotly({
    p <- ggplot(df, aes(x = Earnings_USD, y = Net_Profit, color = Project_Type)) +
      geom_point(aes(frame = Platform), size = 3, alpha = 0.7) +
      geom_smooth(method = "lm", se = FALSE, color = "black") +
      facet_wrap(~Project_Type, scales = "free", ncol = 2) +
      theme_minimal(base_size = 14) +
      theme(
        panel.spacing = unit(0, "lines"),
        strip.text = element_text(size = 14, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1)
      ) +
      labs(
        title = "Net Profit vs Earnings by Platform & Project Type",
        x = "Earnings (USD)",
        y = "Net Profit (USD)"
      )
    
    ggplotly(p, tooltip = c("x", "y", "frame")) %>%
      layout(
        updatemenus = list(
          list(
            type = "buttons",
            direction = "left",
            x = 0.1,
            y = -0.15,
            buttons = list(
              list(
                method = "animate",
                args = list(NULL, list(mode = "immediate", frame = list(duration = 1000), transition = list(duration = 500))),
                label = "Play"
              )
            )
          )
        )
      ) %>%
      animation_opts(
        frame = 1000,
        redraw = TRUE
      ) %>%
      animation_slider(
        currentvalue = list(prefix = "Platform: ")
      )
  })
  
  # Animated Dumbbell Plot
  output$animated_dumbbell_plot <- renderPlotly({
    dumbbell_data <- df %>%
      filter(!is.na(Hourly_Rate), !is.na(Net_Profit), !is.na(Platform), !is.na(Experience_Level)) %>%
      group_by(Experience_Level, Platform) %>%
      summarise(
        Avg_Hourly = mean(Hourly_Rate, na.rm = TRUE),
        Avg_Profit = mean(Net_Profit, na.rm = TRUE),
        .groups = "drop"
      )
    
    plot_ly(dumbbell_data, y = ~Platform, frame = ~Experience_Level) %>%
      add_markers(x = ~Avg_Hourly, name = "Hourly Rate", color = I("skyblue"), size = I(100)) %>%
      add_markers(x = ~Avg_Profit, name = "Net Profit", color = I("orange"), size = I(100)) %>%
      add_segments(x = ~Avg_Hourly, xend = ~Avg_Profit, y = ~Platform, yend = ~Platform,
                   line = list(color = 'gray', width = 5)) %>%
      layout(
        title = "Dumbbell Chart Animated by Experience Level",
        xaxis = list(title = "Amount (USD)"),
        yaxis = list(title = "Platform"),
        showlegend = TRUE
      ) %>%
      animation_opts(frame = 1000, transition = 500, redraw = TRUE) %>%
      animation_slider(currentvalue = list(prefix = "Experience: "))
  })
  
}

#### Run the App ####
shinyApp(ui = ui, server = server)
