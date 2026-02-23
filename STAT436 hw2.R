suppressPackageStartupMessages({
  library(shiny)
  library(dplyr)
  library(ggplot2)
  library(lubridate)
  library(scales)
  library(DT)
})


DATA_URL <- "https://gist.githubusercontent.com/nnbphuong/38db511db14542f3ba9ef16e69d3814c/raw/3a77ff9d97c504d3ec3210b12fde7242b8c6ab63/Superstore.csv"

safe_read_superstore <- function(url) {
  # Read CSV
  dat <- tryCatch(
    read.csv(url, stringsAsFactors = FALSE, check.names = FALSE),
    error = function(e) NULL
  )
  if (is.null(dat)) {
    stop(
      "Failed to load data from the public link.\n",
      "Please check your internet connection and that the URL is accessible.\n",
      "URL: ", url
    )
  }
  dat
}

clean_superstore <- function(dat) {
  # Standardize columns and types
  dat %>%
    mutate(
      `Order Date` = as.Date(`Order Date`),
      `Ship Date`  = as.Date(`Ship Date`),
      Region       = as.factor(Region),
      Category     = as.factor(Category),
      `Sub-Category` = as.factor(`Sub-Category`),
      Discount     = as.numeric(Discount),
      Sales        = as.numeric(Sales),
      Profit       = as.numeric(Profit),
      Quantity     = as.integer(Quantity)
    ) %>%
    filter(!is.na(`Order Date`)) %>%
    mutate(
      Profit_Margin = ifelse(Sales == 0, NA_real_, Profit / Sales),
      YearMonth = floor_date(`Order Date`, "month")
    )
}

metric_label <- function(metric) {
  switch(
    metric,
    "Sales" = "Sales ($)",
    "Profit" = "Profit ($)",
    "Profit Margin" = "Profit Margin (Profit / Sales)",
    "Sales"
  )
}

metric_value <- function(dat, metric) {
  if (metric == "Sales") return(dat$Sales)
  if (metric == "Profit") return(dat$Profit)
  if (metric == "Profit Margin") return(dat$Profit_Margin)
  dat$Sales
}

format_metric <- function(x, metric) {
  if (metric %in% c("Sales", "Profit")) dollar(x)
  else percent(x, accuracy = 0.1)
}

summarize_kpis <- function(dat) {
  tibble(
    `Orders` = n_distinct(dat$`Order ID`),
    `Customers` = n_distinct(dat$`Customer ID`),
    `Total Sales` = sum(dat$Sales, na.rm = TRUE),
    `Total Profit` = sum(dat$Profit, na.rm = TRUE),
    `Profit Margin` = sum(dat$Profit, na.rm = TRUE) / sum(dat$Sales, na.rm = TRUE),
    `Avg Discount` = mean(dat$Discount, na.rm = TRUE)
  )
}

top_loss_subcats <- function(dat, n = 8) {
  dat %>%
    group_by(`Sub-Category`) %>%
    summarise(
      Sales = sum(Sales, na.rm = TRUE),
      Profit = sum(Profit, na.rm = TRUE),
      Profit_Margin = Profit / Sales,
      .groups = "drop"
    ) %>%
    arrange(Profit) %>%
    slice_head(n = n)
}

top_profit_subcats <- function(dat, n = 8) {
  dat %>%
    group_by(`Sub-Category`) %>%
    summarise(
      Sales = sum(Sales, na.rm = TRUE),
      Profit = sum(Profit, na.rm = TRUE),
      Profit_Margin = Profit / Sales,
      .groups = "drop"
    ) %>%
    arrange(desc(Profit)) %>%
    slice_head(n = n)
}

# UI

ui <- fluidPage(
  titlePanel("Superstore: Do Discounts Actually Improve Profit?"),
  
  tags$div(
    style = "max-width: 1050px; margin-bottom: 10px;",
    tags$p(
      "This app explores the tradeoff between discounting, sales, and profitability in a retail dataset.",
      "Use the filters to focus on specific time windows, regions, and product categories."
    ),
    tags$p(
      tags$strong("Key question: "),
      "When we discount products to boost sales, are we also sacrificing profit—sometimes turning sales into losses?"
    )
  ),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      
      tags$h4("Filters (dynamic queries)"),
      
      sliderInput(
        "date_range", "Order Date range:",
        min = as.Date("2014-01-01"), max = as.Date("2018-12-31"),
        value = c(as.Date("2016-01-01"), as.Date("2018-12-31")),
        timeFormat = "%Y-%m-%d"
      ),
      
      selectInput("region", "Region:", choices = c("All"), selected = "All"),
      selectInput("category", "Category:", choices = c("All"), selected = "All", multiple = TRUE),
      selectInput("subcat", "Sub-Category:", choices = c("All"), selected = "All", multiple = TRUE),
      
      hr(),
      
      selectInput(
        "metric", "Metric for trends:",
        choices = c("Sales", "Profit", "Profit Margin"),
        selected = "Profit"
      ),
      
      checkboxInput("show_fit", "Show fitted trend (scatter plot)", value = TRUE),
      checkboxInput("log_sales_size", "Use log(Sales) for point size (scatter)", value = TRUE),
      
      hr(),
      
      sliderInput(
        "discount_cap", "Max Discount shown in scatter (to reduce clutter):",
        min = 0, max = 0.9, value = 0.8, step = 0.05
      ),
      
      tags$small(
        "Tip: Profit Margin can be noisy for tiny orders; try filtering by Category/Sub-Category for clearer patterns."
      )
    ),
    
    mainPanel(
      width = 9,
      
      tabsetPanel(
        tabPanel(
          "Overview",
          tags$h4("Summary"),
          verbatimTextOutput("summary_text"),
          DTOutput("kpi_table"),
          tags$hr(),
          tags$h4("Monthly trend"),
          plotOutput("trend_plot", height = 320)
        ),
        
        tabPanel(
          "Discount vs Profit",
          tags$p(
            "Each point is an order line. X = discount, Y = profit. ",
            "This view helps identify where discounting correlates with losses."
          ),
          plotOutput("scatter_plot", height = 420),
          tags$hr(),
          tags$h4("Most unprofitable / most profitable sub-categories (within current filters)"),
          fluidRow(
            column(6, DTOutput("loss_table")),
            column(6, DTOutput("profit_table"))
          )
        ),
        
        tabPanel(
          "Data",
          tags$p("Filtered rows are shown below (first 2,000 rows)."),
          DTOutput("data_table")
        )
      )
    )
  )
)

# Server

server <- function(input, output, session) {
  
  # Load & clean 
  raw_dat <- safe_read_superstore(DATA_URL)
  base_dat <- clean_superstore(raw_dat)
  
  # Populate inputs after data load
  observe({
    updateSelectInput(session, "region", choices = c("All", sort(unique(as.character(base_dat$Region)))))
    updateSelectInput(session, "category", choices = c("All", sort(unique(as.character(base_dat$Category)))), selected = "All")
    updateSelectInput(session, "subcat", choices = c("All", sort(unique(as.character(base_dat$`Sub-Category`)))), selected = "All")
    
    # Update date slider bounds to match data
    updateSliderInput(
      session, "date_range",
      min = min(base_dat$`Order Date`, na.rm = TRUE),
      max = max(base_dat$`Order Date`, na.rm = TRUE),
      value = c(
        max(min(base_dat$`Order Date`, na.rm = TRUE), as.Date("2016-01-01")),
        min(max(base_dat$`Order Date`, na.rm = TRUE), as.Date("2018-12-31"))
      )
    )
  })
  
  # Core reactive data
  filtered_dat <- reactive({
    d <- base_dat %>%
      filter(`Order Date` >= input$date_range[1], `Order Date` <= input$date_range[2])
    
    if (!is.null(input$region) && input$region != "All") {
      d <- d %>% filter(as.character(Region) == input$region)
    }
    
    # Category and Sub-Category
    if (!is.null(input$category) && !("All" %in% input$category)) {
      d <- d %>% filter(as.character(Category) %in% input$category)
    }
    if (!is.null(input$subcat) && !("All" %in% input$subcat)) {
      d <- d %>% filter(as.character(`Sub-Category`) %in% input$subcat)
    }
    
    d
  })
  
  # KPIs reactive
  kpis <- reactive({
    summarize_kpis(filtered_dat())
  })
  
  # Trend data reactive
  trend_dat <- reactive({
    d <- filtered_dat()
    
    d %>%
      group_by(YearMonth) %>%
      summarise(
        Sales = sum(Sales, na.rm = TRUE),
        Profit = sum(Profit, na.rm = TRUE),
        Profit_Margin = sum(Profit, na.rm = TRUE) / sum(Sales, na.rm = TRUE),
        Avg_Discount = mean(Discount, na.rm = TRUE),
        .groups = "drop"
      )
  })
  
  # Scatter data reactive
  scatter_dat <- reactive({
    filtered_dat() %>%
      filter(!is.na(Discount), !is.na(Profit), Discount <= input$discount_cap)
  })
  
  # Outputs
  output$summary_text <- renderText({
    d <- filtered_dat()
    kp <- kpis()
    
    if (nrow(d) == 0) return("No data matches the current filters.")
    
    # Simple narrative (helps “annotated with text” requirement)
    pm <- kp$`Profit Margin`[1]
    ad <- kp$`Avg Discount`[1]
    msg <- paste0(
      "Within the current filters:\n",
      "- Orders: ", kp$Orders[1], " | Customers: ", kp$Customers[1], "\n",
      "- Total Sales: ", dollar(kp$`Total Sales`[1]), "\n",
      "- Total Profit: ", dollar(kp$`Total Profit`[1]), "\n",
      "- Profit Margin: ", percent(pm, accuracy = 0.1), "\n",
      "- Avg Discount: ", percent(ad, accuracy = 0.1), "\n\n",
      "Use the 'Discount vs Profit' tab to see whether discounting tends to coincide with losses ",
      "and which sub-categories are most affected."
    )
    msg
  })
  
  output$kpi_table <- renderDT({
    kp <- kpis()
    if (nrow(kp) == 0) return(datatable(data.frame()))
    
    show <- kp %>%
      mutate(
        `Total Sales` = dollar(`Total Sales`),
        `Total Profit` = dollar(`Total Profit`),
        `Profit Margin` = percent(`Profit Margin`, accuracy = 0.1),
        `Avg Discount` = percent(`Avg Discount`, accuracy = 0.1)
      )
    
    datatable(show, options = list(dom = "t", pageLength = 5), rownames = FALSE)
  })
  
  output$trend_plot <- renderPlot({
    td <- trend_dat()
    if (nrow(td) == 0) return(NULL)
    
    metric <- input$metric
    y <- if (metric == "Sales") td$Sales else if (metric == "Profit") td$Profit else td$Profit_Margin
    
    p <- ggplot(td, aes(x = YearMonth, y = y)) +
      geom_line(linewidth = 0.9) +
      geom_point(size = 1.6) +
      labs(
        x = "Month",
        y = metric_label(metric),
        title = paste0("Monthly trend: ", metric_label(metric)),
        subtitle = "Aggregated within the current filters"
      ) +
      scale_x_date(date_labels = "%Y-%m") +
      theme_minimal(base_size = 12)
    
    # Format y-axis nicely
    if (metric %in% c("Sales", "Profit")) {
      p <- p + scale_y_continuous(labels = dollar)
    } else {
      p <- p + scale_y_continuous(labels = percent_format(accuracy = 1))
    }
    
    p
  })
  
  output$scatter_plot <- renderPlot({
    d <- scatter_dat()
    if (nrow(d) == 0) return(NULL)
    
    # Size mapping: sales vs log(sales)
    size_var <- if (isTRUE(input$log_sales_size)) log1p(d$Sales) else d$Sales
    
    p <- ggplot(d, aes(x = Discount, y = Profit)) +
      geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.6) +
      geom_point(aes(color = Category, size = size_var), alpha = 0.55) +
      labs(
        title = "Discount vs Profit (per order line)",
        subtitle = paste0(
          "Discount capped at ", percent(input$discount_cap, accuracy = 1),
          " to reduce clutter. Point size reflects ", if (isTRUE(input$log_sales_size)) "log(1+Sales)" else "Sales", "."
        ),
        x = "Discount",
        y = "Profit ($)"
      ) +
      scale_x_continuous(labels = percent_format(accuracy = 1), limits = c(0, input$discount_cap)) +
      scale_y_continuous(labels = dollar) +
      guides(size = "none") +
      theme_minimal(base_size = 12)
    
    if (isTRUE(input$show_fit)) {
      # Simple trend line (overall)
      p <- p + geom_smooth(method = "lm", se = FALSE, linewidth = 0.9)
    }
    
    p
  })
  
  output$loss_table <- renderDT({
    d <- filtered_dat()
    if (nrow(d) == 0) return(datatable(data.frame()))
    
    loss <- top_loss_subcats(d, n = 8) %>%
      mutate(
        Sales = dollar(Sales),
        Profit = dollar(Profit),
        Profit_Margin = percent(Profit_Margin, accuracy = 0.1)
      )
    
    datatable(
      loss,
      options = list(dom = "t", pageLength = 8),
      rownames = FALSE
    )
  })
  
  output$profit_table <- renderDT({
    d <- filtered_dat()
    if (nrow(d) == 0) return(datatable(data.frame()))
    
    prof <- top_profit_subcats(d, n = 8) %>%
      mutate(
        Sales = dollar(Sales),
        Profit = dollar(Profit),
        Profit_Margin = percent(Profit_Margin, accuracy = 0.1)
      )
    
    datatable(
      prof,
      options = list(dom = "t", pageLength = 8),
      rownames = FALSE
    )
  })
  
  output$data_table <- renderDT({
    d <- filtered_dat()
    if (nrow(d) == 0) return(datatable(data.frame()))
    
    show <- d %>%
      select(
        `Order ID`, `Order Date`, Region, Category, `Sub-Category`,
        Sales, Profit, Discount, Quantity, `Ship Mode`, State, City
      ) %>%
      mutate(
        Sales = round(Sales, 2),
        Profit = round(Profit, 2),
        Discount = round(Discount, 2)
      )
    
    datatable(
      head(show, 2000),
      options = list(pageLength = 12, scrollX = TRUE),
      rownames = FALSE
    )
  })
}

shinyApp(ui, server)