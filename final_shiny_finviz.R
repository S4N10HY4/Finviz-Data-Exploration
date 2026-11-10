library(shiny)
library(dplyr)
library(ggplot2)
library(scales)
library(shinythemes)

# Load data
data <- read.csv("~/Downloads/finviz_data.csv")

website_data <- data %>%
  filter(!is.na(Market.Cap), !is.na(P.E))

# UI
ui <- navbarPage(
  "Finviz Stock Market Explorer",
  theme = shinytheme("flatly"),
  
  tabPanel("Data",
           fluidRow(
             column(3,
                    selectInput("data_sector", "Sector",
                                choices = c("All", sort(unique(as.character(na.omit(website_data$Sector))))),
                                selected = "All")
             ),
             column(3,
                    selectInput("data_country", "Country",
                                choices = c("All", sort(unique(as.character(na.omit(website_data$Country))))),
                                selected = "All")
             ),
             column(3,
                    textInput("data_search", "Search Company / Ticker", "")
             ),
             column(3,
                    br(),
                    downloadButton("download_data", "Download CSV")
             )
           ),
           textOutput("data_info"),
           textOutput("filtered_info"),
           br(),
           dataTableOutput("data_table")
  ),
  
  tabPanel("Market Cap vs Volume",
           helpText("Click and drag to select points (brush), then double-click inside the box to zoom in. Double-click again to zoom out."),
           plotOutput("plot_mcap_volume", height = "650px",
                      dblclick = "plot_mcap_dblclick",
                      brush = brushOpts(
                        id = "plot_mcap_brush",
                        resetOnNew = TRUE
                      )
           ),
           h4("Correlation between Market Cap and Volume (Brushed Data)"),
           tableOutput("table_mcap_volume_cor"),
           h4("Selected Companies in Brush Box"),
           dataTableOutput("table_mcap_brushed")
  ),
  
  tabPanel("Industry Volume",
           plotOutput("plot_industry_volume", height = "450px"),
           tableOutput("table_industry_volume")
  ),
  
  tabPanel("Countries",
           fluidRow(
             column(4,
                    radioButtons("country_measure", "Rank countries by:",
                                 choices = c("Total market cap" = "total",
                                             "Average market cap per company" = "average"))
             ),
             column(4,
                    selectInput("country_sector", "Filter by Sector:",
                                choices = c("All", sort(unique(as.character(na.omit(website_data$Sector))))),
                                selected = "All")
             ),
             column(4,
                    sliderInput("country_min_comp", "Minimum Companies in Country:",
                                min = 1, max = 30, value = 1, step = 1)
             )
           ),
           plotOutput("plot_countries", height = "390px"),
           tableOutput("table_countries")
  ),
  
  tabPanel("Sectors",
           fluidRow(
             column(5,
                    radioButtons("sector_measure", "Rank sectors by:",
                                 choices = c("Total Market Cap" = "total",
                                             "Average Market Cap" = "average",
                                             "Number of Companies" = "count",
                                             "Market Cap Contribution (%)" = "contribution"))
             ),
             column(4,
                    selectInput("sector_country", "Filter by Country:",
                                choices = c("All", sort(unique(as.character(na.omit(website_data$Country))))),
                                selected = "All")
             ),
             column(3,
                    br(),
                    checkboxInput("color_by_change", "Color by +ve / -ve % Change", FALSE)
             )
           ),
           plotOutput("plot_sector_mcap", height = "450px"),
           tableOutput("table_sector_mcap")
  ),
  
  tabPanel("Sector Volatility",
           checkboxInput("zoom_volatility", "Zoom in (ignore extreme values)", FALSE),
           plotOutput("plot_volatility", height = "700px")
  ),
  
  tabPanel("P/E vs Price",
           helpText("Click and drag to select points (brush), then double-click inside the box to zoom in. Double-click again to zoom out."),
           plotOutput("plot_pe_price", height = "650px",
                      dblclick = "plot_pe_dblclick",
                      brush = brushOpts(
                        id = "plot_pe_brush",
                        resetOnNew = TRUE
                      )
           ),
           h4("Correlation between P/E and Price (Brushed Data)"),
           tableOutput("table_pe_price_cor"),
           h4("Selected Companies in Brush Box"),
           dataTableOutput("table_pe_brushed")
  ),
  
  tabPanel("Data Analysis",
           h3("Summary by sector"),
           helpText("We first bifurcate the dataset based on its 11 sectors and compute the company count, average P/E, average Market Cap, and average % Change for each sector..."),
           dataTableOutput("table_sector_summary"),
           
           h3("Hot sectors (highest average % change)"),
           helpText("Sorting the sector summary in descending order of average % change gives the sectors with the strongest positive movement, which we call hot sectors."),
           dataTableOutput("table_hot_sectors"),
           
           h3("Cheap sectors (lowest average P/E)"),
           helpText("Sorting the sector summary in ascending order of average P/E gives the cheap sectors..."),
           dataTableOutput("table_cheap_sectors"),
           
           h3("Correlation between volume and % change"),
           helpText("Volume is the number of stocks traded and % change is the overnight change or return..."),
           sliderInput("vol_change_quantile",
                       "Select Quantile Threshold for Volume:",
                       min = 0, max = 0.99, value = 0.91, step = 0.01),
           textOutput("notable_summary_info"),
           br(),
           dataTableOutput("table_vol_change_cor"),
           
           h3("Market cap concentration (top 10 companies)"),
           helpText("From this analysis, we conclude that the stock market is highly concentrated and a few giant companies drive most of the total market cap."),
           dataTableOutput("table_concentration"),
           dataTableOutput("table_top10")
  )
)

# Server
server <- function(input, output, session) {
  
  # Changed from cut_short_scale() to label_scientific()
  sci_fmt <- label_scientific()
  
  format_mcap_col <- function(df) {
    if (nrow(df) > 0 && "Market.Cap" %in% names(df)) {
      df$Market.Cap <- sci_fmt(df$Market.Cap)
    }
    df
  }
  
  # Data tab
  filtered_data <- reactive({
    d <- website_data
    
    if (input$data_sector != "All") {
      d <- d %>% filter(Sector == input$data_sector)
    }
    if (input$data_country != "All") {
      d <- d %>% filter(Country == input$data_country)
    }
    
    s <- tolower(trimws(input$data_search))
    if (nchar(s) > 0) {
      d <- d %>%
        filter(grepl(s, tolower(Company), fixed = TRUE) |
                 grepl(s, tolower(Ticker), fixed = TRUE))
    }
    d
  })
  
  output$data_info <- renderText({
    paste("Total companies :", nrow(data),
          "| Companies with market cap and P/E:", nrow(website_data))
  })
  
  output$filtered_info <- renderText({
    paste("Companies after filtering:", nrow(filtered_data()),
          "of", nrow(website_data))
  })
  
  output$data_table <- renderDataTable({
    format_mcap_col(filtered_data())
  })
  
  output$download_data <- downloadHandler(
    filename = function() { paste0("filtered_finviz_data_", Sys.Date(), ".csv") },
    content = function(file) { write.csv(filtered_data(), file, row.names = FALSE) }
  )
  
  
  # --- Market cap vs volume ---
  
  selected_mcap <- reactiveVal(website_data)
  ranges_mcap <- reactiveValues(x = NULL, y = NULL) # Store zoom coordinates
  
  observeEvent(input$plot_mcap_brush, {
    b <- input$plot_mcap_brush
    if (is.null(b)) {
      selected_mcap(website_data)
    } else {
      df <- website_data %>%
        filter(Market.Cap >= b$xmin, Market.Cap <= b$xmax,
               Volume >= b$ymin, Volume <= b$ymax)
      selected_mcap(df)
    }
  }, ignoreNULL = FALSE)
  
  # Double-click zoom logic for Market Cap vs Volume
  observeEvent(input$plot_mcap_dblclick, {
    brush <- input$plot_mcap_brush
    if (!is.null(brush)) {
      ranges_mcap$x <- c(brush$xmin, brush$xmax)
      ranges_mcap$y <- c(brush$ymin, brush$ymax)
    } else {
      ranges_mcap$x <- NULL
      ranges_mcap$y <- NULL
    }
  })
  
  output$plot_mcap_volume <- renderPlot({
    ggplot(website_data, aes(x = Market.Cap, y = Volume)) +
      geom_point(alpha = 0.5, color = "steelblue") +
      scale_x_continuous(labels = sci_fmt) +
      scale_y_continuous(labels = sci_fmt) +
      coord_cartesian(xlim = ranges_mcap$x, ylim = ranges_mcap$y, expand = FALSE) + 
      theme_minimal() +
      labs(title = "Market Cap vs Volume",
           x = "Market Cap", y = "Volume")
  })
  
  output$table_mcap_volume_cor <- renderTable({
    df <- selected_mcap()
    data.frame(
      Measure = "Correlation between Market Cap and Volume (Brushed Data)",
      Companies = nrow(df),
      Value = if (nrow(df) > 1) cor(df$Market.Cap, df$Volume, use = "complete.obs") else NA
    )
  }, digits = 4)
  
  output$table_mcap_brushed <- renderDataTable({
    format_mcap_col(selected_mcap())
  })
  
  
  # Industry volume
  top_industries <- reactive({
    website_data %>%
      group_by(Industry) %>%
      summarize(Total_Volume = sum(Volume, na.rm = TRUE)) %>%
      arrange(desc(Total_Volume)) %>%
      head(10)
  })
  
  output$plot_industry_volume <- renderPlot({
    ggplot(top_industries(), aes(x = reorder(Industry, Total_Volume), y = Total_Volume)) +
      geom_col(fill = "steelblue") +
      coord_flip() +
      scale_y_continuous(labels = sci_fmt) +
      theme_minimal() +
      labs(title = "Industry vs Volume Traded",
           x = "Industry", y = "Total Volume")
  })
  
  output$table_industry_volume <- renderTable({
    top_industries()
  }, digits = 0)
  
  
  # Countries
  top_countries <- reactive({
    d <- website_data
    
    if (input$country_sector != "All") {
      d <- d %>% filter(Sector == input$country_sector)
    }
    
    global_cap <- sum(d$Market.Cap, na.rm = TRUE)
    d <- d %>% group_by(Country)
    
    if (input$country_measure == "total") {
      d <- d %>% summarize(Market_Cap = sum(Market.Cap, na.rm = TRUE),
                           Companies = n(),
                           Pct_of_Global_Market_Cap = round(sum(Market.Cap, na.rm = TRUE) / global_cap * 100, 2))
    } else {
      d <- d %>% summarize(Market_Cap = mean(Market.Cap, na.rm = TRUE),
                           Companies = n(),
                           Pct_of_Global_Market_Cap = round(sum(Market.Cap, na.rm = TRUE) / global_cap * 100, 2))
    }
    
    d %>%
      filter(Companies >= input$country_min_comp) %>%
      arrange(desc(Market_Cap)) %>%
      head(10)
  })
  
  output$plot_countries <- renderPlot({
    title_text <- ifelse(input$country_measure == "total", 
                         "Country vs Market Cap", 
                         "Country vs Average Market Cap per Company")
    
    ggplot(top_countries(), aes(x = reorder(Country, Market_Cap), y = Market_Cap)) +
      geom_col(fill = "steelblue") +
      coord_flip() +
      scale_y_continuous(labels = sci_fmt) +
      theme_minimal() +
      labs(title = title_text, x = "Country", y = "Market Cap")
  })
  
  output$table_countries <- renderTable({
    top_countries() %>% mutate(Market_Cap = sci_fmt(Market_Cap))
  })
  
  
  # Sectors by market cap
  sector_stats <- reactive({
    d <- website_data
    
    if (input$sector_country != "All") {
      d <- d %>% filter(Country == input$sector_country)
    }
    
    global_cap <- sum(d$Market.Cap, na.rm = TRUE)
    
    d %>%
      group_by(Sector) %>%
      summarize(
        Companies = n(),
        Avg_PE = round(mean(P.E, na.rm = TRUE), 2),
        Avg_Change = round(mean(Change.in., na.rm = TRUE), 2),
        Total_Market_Cap = sum(Market.Cap, na.rm = TRUE),
        Avg_Market_Cap = mean(Market.Cap, na.rm = TRUE),
        Contribution = round(sum(Market.Cap, na.rm = TRUE) / global_cap * 100, 2)
      )
  })
  
  sector_ranked <- reactive({
    col <- switch(input$sector_measure,
                  total = "Total_Market_Cap",
                  average = "Avg_Market_Cap",
                  count = "Companies",
                  contribution = "Contribution")
    d <- sector_stats()
    d$Value <- d[[col]]
    d %>% arrange(desc(Value))
  })
  
  top_sectors <- reactive({ sector_ranked() %>% head(10) })
  
  output$plot_sector_mcap <- renderPlot({
    measure <- input$sector_measure
    y_labels <- if (measure %in% c("total", "average")) sci_fmt else if (measure == "count") label_comma() else label_number(accuracy = 0.1, suffix = "%")
    
    axis_title <- switch(measure,
                         total = "Total Market Cap",
                         average = "Average Market Cap",
                         count = "Number of Companies",
                         contribution = "Market Cap Contribution (%)")
    
    p <- ggplot(top_sectors(), aes(x = reorder(Sector, Value), y = Value))
    
    if (input$color_by_change) {
      p <- p + geom_col(aes(fill = Avg_Change > 0)) +
        scale_fill_manual(values = c(`TRUE` = "seagreen", `FALSE` = "tomato"),
                          labels = c(`TRUE` = "Positive", `FALSE` = "Negative"),
                          name = "Avg % Change")
    } else {
      p <- p + geom_col(fill = "orange")
    }
    
    p + coord_flip() +
      scale_y_continuous(labels = y_labels) +
      theme_minimal() +
      labs(title = paste("Sector vs", axis_title), x = "Sector", y = axis_title)
  })
  
  output$table_sector_mcap <- renderTable({
    sector_ranked() %>%
      transmute(Sector = Sector, Companies = Companies, `Avg P/E` = Avg_PE, `Avg Change` = Avg_Change, `Market Cap` = sci_fmt(Total_Market_Cap))
  })
  
  
  # Sector volatility
  output$plot_volatility <- renderPlot({
    p <- ggplot(website_data, aes(x = Sector, y = Change.in.)) +
      geom_boxplot(fill = "lightblue", outlier.color = "red", outlier.alpha = 0.5) +
      theme_minimal() +
      labs(title = "Sector Volatility: Distribution of % Change", x = "Sector", y = "Change (%)")
    
    if (input$zoom_volatility) {
      p <- p + coord_flip(ylim = c(-7.5, 7.5)) + labs(title = "Sector Volatility: Distribution of % Change Zoomed")
    } else {
      p <- p + coord_flip()
    }
    p
  })
  
  
  # --- P/E vs Price ---
  
  selected_pe <- reactiveVal(website_data)
  ranges_pe <- reactiveValues(x = NULL, y = NULL) # Store zoom coordinates
  
  observeEvent(input$plot_pe_brush, {
    b <- input$plot_pe_brush
    if (is.null(b)) {
      selected_pe(website_data)
    } else {
      df <- website_data %>%
        filter(P.E >= b$xmin, P.E <= b$xmax,
               Price >= b$ymin, Price <= b$ymax)
      selected_pe(df)
    }
  }, ignoreNULL = FALSE)
  
  # Double-click zoom logic for P/E vs Price
  observeEvent(input$plot_pe_dblclick, {
    brush <- input$plot_pe_brush
    if (!is.null(brush)) {
      ranges_pe$x <- c(brush$xmin, brush$xmax)
      ranges_pe$y <- c(brush$ymin, brush$ymax)
    } else {
      ranges_pe$x <- NULL
      ranges_pe$y <- NULL
    }
  })
  
  output$plot_pe_price <- renderPlot({
    ggplot(website_data, aes(x = P.E, y = Price)) +
      geom_point(alpha = 0.5, color = "steelblue") +
      coord_cartesian(xlim = ranges_pe$x, ylim = ranges_pe$y, expand = FALSE) +
      theme_minimal() +
      labs(title = "P/E vs Price", x = "P/E", y = "Price")
  })
  
  output$table_pe_price_cor <- renderTable({
    df <- selected_pe()
    data.frame(
      Measure = "Correlation between P/E and Price (Brushed Data)",
      Companies = nrow(df),
      Value = if (nrow(df) > 1) cor(df$P.E, df$Price, use = "complete.obs") else NA
    )
  }, digits = 4)
  
  output$table_pe_brushed <- renderDataTable({
    format_mcap_col(selected_pe())
  })
  
  
  # Data analysis
  sector_summary <- reactive({
    website_data %>%
      group_by(Sector) %>%
      summarize(
        Count = n(),
        Avg_PE = round(mean(P.E, na.rm = TRUE), 2),
        Avg_MarketCap = sci_fmt(mean(Market.Cap, na.rm = TRUE)),
        Avg_PctChange = round(mean(Change.in., na.rm = TRUE), 2)
      )
  })
  
  output$table_sector_summary <- renderDataTable({ sector_summary() })
  output$table_hot_sectors <- renderDataTable({ sector_summary() %>% arrange(desc(Avg_PctChange)) })
  output$table_cheap_sectors <- renderDataTable({ sector_summary() %>% arrange(Avg_PE) })
  
  notable_activity <- reactive({
    q <- input$vol_change_quantile
    if (q == 0) {
      website_data %>% arrange(desc(Volume))
    } else {
      volume_threshold <- quantile(website_data$Volume, q, na.rm = TRUE)
      website_data %>% filter(Volume > volume_threshold) %>% arrange(desc(Volume))
    }
  })
  
  output$notable_summary_info <- renderText({
    q <- input$vol_change_quantile
    sub_df <- notable_activity()
    vol_thresh <- sci_fmt(quantile(website_data$Volume, q, na.rm = TRUE)) # Also converted volume output
    
    paste(
      "Volume Quantile Threshold:", q,
      "(Top", round((1 - q) * 100), "% in Volume) |",
      "Companies Chosen:", nrow(sub_df), "out of", nrow(website_data), "|",
      "Volume Threshold:", vol_thresh,
      "| Volume Range:", sci_fmt(min(sub_df$Volume, na.rm = TRUE)), "to", sci_fmt(max(sub_df$Volume, na.rm = TRUE)), " |"
    )
  })
  
  output$table_vol_change_cor <- renderDataTable({
    sub_df <- notable_activity()
    data.frame(
      Measure = c("Correlation between Volume and % Change (All Companies)",
                  paste("Correlation between Volume and % Change (Selected Volume Quantile =", input$vol_change_quantile, ")")),
      Value = round(c(cor(website_data$Volume, website_data$Change.in., use = "complete.obs"),
                      cor(sub_df$Volume, sub_df$Change.in., use = "complete.obs")), 4)
    )
  })
  
  # Market cap concentration
  output$table_concentration <- renderDataTable({
    top10_cap <- website_data %>% arrange(desc(Market.Cap)) %>% head(10) %>% pull(Market.Cap) %>% sum(na.rm = TRUE)
    total_cap <- sum(website_data$Market.Cap, na.rm = TRUE)
    data.frame(Measure = "Share of total market cap held by top 10 companies (%)", Value = round(top10_cap / total_cap * 100, 2))
  })
  
  output$table_top10 <- renderDataTable({
    website_data %>% arrange(desc(Market.Cap)) %>% head(10) %>% select(Ticker, Company, Sector, Market.Cap) %>% format_mcap_col()
  })
}

shinyApp(ui, server)
