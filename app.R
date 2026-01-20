library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)

#############################################
# LOAD & CLEAN DATA
#############################################

df <- read.csv("airline_data.csv")
df.head()

df <- df %>%
  mutate(
    year   = as.numeric(gsub(",", "", year)),
    quarter = as.numeric(quarter),
    fare   = as.numeric(fare),
    passengers = as.numeric(passengers),
    nsmiles = as.numeric(nsmiles),
    year_decimal  = year + (quarter - 1) * 0.25,
    season = case_when(
      quarter == 1 ~ "Winter",
      quarter == 2 ~ "Spring",
      quarter == 3 ~ "Summer",
      quarter == 4 ~ "Fall",
      TRUE ~ "Other"
    ),
    distance_category = case_when(
      nsmiles <= 700 ~ "Short",
      nsmiles <= 1500 ~ "Medium",
      TRUE ~ "Long"
    )
  ) %>%
  filter(!is.na(year), !is.na(quarter), !is.na(fare))

origins      <- sort(unique(df$city1))
destinations <- sort(unique(df$city2))
fare_range   <- range(df$fare, na.rm = TRUE)
fare_max_99  <- as.numeric(quantile(df$fare, 0.99, na.rm = TRUE))

#############################################
# UI
#############################################

ui <- dashboardPage(
  dashboardHeader(title = "Airline Dashboard"),
  
  dashboardSidebar(
    sidebarMenu(
      id = "tabs",
      menuItem("Overview (Q1)", tabName = "overview", icon = icon("chart-line")),
      menuItem("Trip Finder (Q2)", tabName = "q2", icon = icon("plane"))
    ),
    
    ######## Q1 FILTERS ########
    conditionalPanel(
      condition = "input.tabs == 'overview'",
      
      br(), h4("Q1 – Route Explorer"),
      
      selectInput("origin1", "Origin City (Q1):", choices = c("Any", origins)),
      selectInput("dest1", "Destination City (Q1):", choices = c("Any", destinations)),
      
      uiOutput("dynamic_years_q1"),
      checkboxGroupInput("quarters1", "Select Quarter:", choices = 1:4, selected = 1:4)
    ),
    
    ######## Q2 FILTERS ########
    conditionalPanel(
      condition = "input.tabs == 'q2'",
      
      br(), h4("Q2 – Trip Finder"),
      
      selectInput("origin2", "Origin City:", choices = c("Any", origins)),
      selectInput("dest2", "Destination City:", choices = c("Any", destinations)),
      
      checkboxGroupInput(
        "dist_cat", "Distance Category:",
        choices = c("Short", "Medium", "Long"),
        selected = c("Short", "Medium", "Long")
      ),
      
      #### SORT BY ####
      selectInput(
        "sort_by", "Sort Routes By:",
        choices = c(
          "Lowest Fare"       = "lowfare",
          "Highest Fare"      = "highfare",
          "Most Passengers"   = "pass",
          "Longest Distance"  = "dist"
        ),
        selected = "lowfare"
      ),
      
      sliderInput(
        "budget2", "Budget per Ticket ($):",
        min   = floor(fare_range[1]),
        max   = ceiling(fare_max_99),
        value = c(floor(fare_range[1]), ceiling(fare_max_99)),
        step  = 10
      ),
      
      selectInput(
        "season2", "Preferred Season:",
        choices  = c("Any", "Winter", "Spring", "Summer", "Fall"),
        selected = "Any"
      )
    )
  ),
  
  #############################################
  # BODY
  #############################################
  
  dashboardBody(
    
    ##### BADGE CSS #####
    tags$head(tags$style(HTML("
      .badge {
        padding: 4px 8px;
        border-radius: 12px;
        font-size: 12px;
        font-weight: 600;
        color: black;
      }
      .short-badge { background-color: #d5e8ff; }
      .medium-badge { background-color: #d9f7d8; }
      .long-badge  { background-color: #fff4b3; }
    "))),
    
    tabItems(
      
      ######## TAB 1: Q1 ########
      tabItem(
        tabName = "overview",
        
        fluidRow(
          valueBoxOutput("avg_fare_box", width = 6),
          valueBoxOutput("avg_pass_box", width = 6)
        ),
        
        hr(),
        
        h3(textOutput("fare_title")),
        plotlyOutput("fare_plot", height = "350px"),
        
        h3(textOutput("pass_title")),
        plotlyOutput("pass_plot", height = "350px")
      ),
      
      ######## TAB 2: Q2 ########
      tabItem(
        tabName = "q2",
        
        h2("Trip Finder (Q2)"),
        p("Select origin, destination, season, and budget to explore every available route."),
        
        fluidRow(
          valueBoxOutput("q2_n_routes",  width = 4),
          valueBoxOutput("q2_cheapest",  width = 4),
          valueBoxOutput("q2_premium",   width = 4)
        ),
        
        br(),
        DTOutput("trip_table"),
        br(),
        
        # Summary of the route that was clicked
        textOutput("selected_route_summary"),
        br(),
        
        # Info-only details panel (no graphs)
        uiOutput("route_details_panel"),
        
        # Global summary of all matching routes
        textOutput("q2_summary_text"),
        br(),
        
        div(style="font-size:14px; color:#555; margin-left:0px; margin-bottom:5px; margin-top:5px;",
            
            HTML("Distance Categories:</> 
                 🟦 Short (<700 mi) •
                 🟩 Medium (700–1500 mi) •
                 🟧 Long (>1500 mi)"),
            
            br(),
            
            HTML("Passenger Metric:</b> Avg Passengers reflects <i>quarterly</i> demand.")
        )
      )
    )
  )
)

#############################################
# SERVER
#############################################

server <- function(input, output, session) {
  
  ############################################################
  # Q1: ROUTE EXPLORER
  ############################################################
  
  observeEvent(input$origin1, {
    if (input$origin1 == "Any") {
      updateSelectInput(session, "dest1", choices = c("Any", destinations), selected = "Any")
    } else {
      valid <- df %>% filter(city1 == input$origin1) %>% pull(city2) %>% unique() %>% sort()
      updateSelectInput(session, "dest1", choices = c("Any", valid), selected = "Any")
    }
  })
  
  output$fare_title <- renderText({
    if (input$origin1 == "Any" & input$dest1 == "Any")
      return("Average Fare Over Time (All Routes)")
    if (input$origin1 != "Any" & input$dest1 == "Any")
      return(paste("Average Fare — Departures from", input$origin1))
    if (input$origin1 == "Any" & input$dest1 != "Any")
      return(paste("Average Fare — Arrivals to", input$dest1))
    paste("Average Fare:", input$origin1, "→", input$dest1)
  })
  
  output$pass_title <- renderText({
    if (input$origin1 == "Any" & input$dest1 == "Any")
      return("Average Passengers Over Time (All Routes)")
    if (input$origin1 != "Any" & input$dest1 == "Any")
      return(paste("Average Passengers — Departures from", input$origin1))
    if (input$origin1 == "Any" & input$dest1 != "Any")
      return(paste("Average Passengers — Arrivals to", input$dest1))
    paste("Average Passengers:", input$origin1, "→", input$dest1)
  })
  
  output$dynamic_years_q1 <- renderUI({
    df_sub <- df
    if (input$origin1 != "Any") df_sub <- df_sub %>% filter(city1 == input$origin1)
    if (input$dest1 != "Any")   df_sub <- df_sub %>% filter(city2 == input$dest1)
    
    yr_range <- range(df_sub$year, na.rm = TRUE)
    
    sliderInput(
      "year_filter1", "Years:",
      min = yr_range[1], max = yr_range[2],
      value = yr_range, step = 1, sep = ""
    )
  })
  
  filtered_q1 <- reactive({
    req(input$year_filter1)
    
    df1 <- df
    if (input$origin1 != "Any") df1 <- df1 %>% filter(city1 == input$origin1)
    if (input$dest1   != "Any") df1 <- df1 %>% filter(city2 == input$dest1)
    
    df1 %>% filter(
      year >= input$year_filter1[1],
      year <= input$year_filter1[2],
      quarter %in% input$quarters1
    )
  })
  
  output$avg_fare_box <- renderValueBox({
    df2 <- filtered_q1()
    if (nrow(df2) == 0)
      return(valueBox("No Data", "Avg Fare", icon = icon("dollar-sign"), color = "orange"))
    
    valueBox(
      paste0("$", round(mean(df2$fare), 2)),
      "Avg Fare",
      icon = icon("dollar-sign"),
      color = "blue"
    )
  })
  
  output$avg_pass_box <- renderValueBox({
    df2 <- filtered_q1()
    if (nrow(df2) == 0)
      return(valueBox("No Data", "Avg Passengers", icon = icon("users"), color = "purple"))
    
    valueBox(
      round(mean(df2$passengers)),
      "Avg Passengers",
      icon = icon("users"),
      color = "green"
    )
  })
  
  ############################################################
  # Q1 PLOTS
  ############################################################
  
  output$fare_plot <- renderPlotly({
    df2 <- filtered_q1()
    if (nrow(df2)==0) return(NULL)
    
    df_plot <- df2 %>%
      group_by(year, quarter) %>%
      summarise(fare = mean(fare), .groups="drop") %>%
      mutate(
        year_decimal = year + (quarter - 1)*0.25,
        tooltip = paste0(
          "Year: ", year,
          "<br>Quarter: Q", quarter,
          "<br>Avg Fare: $", round(fare,2)
        )
      )
    
    p <- ggplot(df_plot, aes(
      x = year_decimal,
      y = fare,
      group = 1,
      text = tooltip
    )) +
      geom_line(color="#1f77b4", linewidth=1.2) +
      geom_point(color="#1f77b4", size=2) +
      scale_x_continuous(
        breaks = unique(df_plot$year),
        labels = unique(df_plot$year)
      ) +
      labs(x="Year", y="Avg Fare ($USD)") +
      theme_minimal()
    
    ggplotly(p, tooltip="text")
  })
  
  output$pass_plot <- renderPlotly({
    df2 <- filtered_q1()
    if (nrow(df2)==0) return(NULL)
    
    df_plot <- df2 %>%
      group_by(year, quarter) %>%
      summarise(passengers = mean(passengers), .groups="drop") %>%
      mutate(
        year_decimal = year + (quarter - 1)*0.25,
        tooltip = paste0(
          "Year: ", year,
          "<br>Quarter: Q", quarter,
          "<br>Avg Passengers: ", round(passengers)
        )
      )
    
    p <- ggplot(df_plot, aes(
      x = year_decimal,
      y = passengers,
      group = 1,
      text = tooltip
    )) +
      geom_line(color="#228B22", linewidth=1.2) +
      geom_point(color="#228B22", size=2) +
      scale_x_continuous(
        breaks = unique(df_plot$year),
        labels = unique(df_plot$year)
      ) +
      labs(x="Year", y="Avg Passengers") +
      theme_minimal()
    
    ggplotly(p, tooltip="text")
  })
  
  ############################################################
  # Q2: TRIP FINDER
  ############################################################
  
  observeEvent(input$origin2, {
    if (input$origin2 == "Any") {
      updateSelectInput(session, "dest2", choices = c("Any", destinations), selected = "Any")
    } else {
      valid <- df %>% filter(city1 == input$origin2) %>% pull(city2) %>% unique() %>% sort()
      updateSelectInput(session, "dest2", choices = c("Any", valid), selected = "Any")
    }
  })
  
  q2_candidates <- reactive({
    df2 <- df
    
    if (input$origin2 != "Any") df2 <- df2 %>% filter(city1 == input$origin2)
    if (input$dest2   != "Any") df2 <- df2 %>% filter(city2 == input$dest2)
    if (input$season2 != "Any") df2 <- df2 %>% filter(season == input$season2)
    
    df2 <- df2 %>% filter(distance_category %in% input$dist_cat)
    
    df2 %>%
      group_by(route, category, nsmiles) %>%
      summarise(
        avg_fare = mean(fare),
        avg_passengers = mean(passengers),
        .groups="drop"
      ) %>%
      filter(
        avg_fare >= input$budget2[1],
        avg_fare <= input$budget2[2]
      )
  })
  
  ###########################################################
  # SORTING
  ###########################################################
  
  q2_sorted <- reactive({
    cand <- q2_candidates()
    if (nrow(cand)==0) return(cand)
    
    if (input$sort_by == "lowfare")
      cand <- cand %>% arrange(avg_fare)
    else if (input$sort_by == "highfare")
      cand <- cand %>% arrange(desc(avg_fare))
    else if (input$sort_by == "pass")
      cand <- cand %>% arrange(desc(avg_passengers))
    else if (input$sort_by == "dist")
      cand <- cand %>% arrange(desc(nsmiles))
    
    cand
  })
  
  ###########################################################
  # SHOW ALL ROUTES (FULL TABLE)
  ###########################################################
  
  q2_all <- reactive({
    cand <- q2_sorted()
    if (nrow(cand)==0) return(cand)
    
    cand %>%
      mutate(
        `Avg Fare ($)` = round(avg_fare,2),
        `Distance (mi)` = round(nsmiles),
        `Avg Passengers (Quarterly)` = round(avg_passengers)
      ) %>%
      select(
        Route = route,
        Category = category,
        `Avg Fare ($)`,
        `Distance (mi)`,
        `Avg Passengers (Quarterly)`
      )
  })
  
  ############################################################
  # Q2 VALUE BOXES
  ############################################################
  
  output$q2_n_routes <- renderValueBox({
    n <- nrow(q2_candidates())
    valueBox(
      value=n,
      subtitle="Routes matching filters",
      icon=icon("route"),
      color=if(n>0) "teal" else "red"
    )
  })
  
  output$q2_cheapest <- renderValueBox({
    cand <- q2_sorted()
    if (nrow(cand)==0)
      return(valueBox("—","Cheapest Route",icon=icon("tag"),color="yellow"))
    
    cheapest <- cand %>% slice(1)
    
    valueBox(
      value=paste0("$",round(cheapest$avg_fare,2)),
      subtitle="Cheapest Avg Fare",
      icon=icon("tag"),
      color="yellow"
    )
  })
  
  output$q2_premium <- renderValueBox({
    cand <- q2_sorted()
    if (nrow(cand)==0)
      return(valueBox("—","Most Expensive Route",icon=icon("plane"),color="red"))
    
    premium <- cand %>% slice(n())
    
    valueBox(
      value=paste0("$",round(premium$avg_fare,2)),
      subtitle="Most Expensive (in budget)",
      icon=icon("plane"),
      color="red"
    )
  })
  
  ##########################
  # TRIP TABLE
  ##########################
  
  output$trip_table <- renderDT({
    all <- q2_all()
    
    if (is.null(all) || nrow(all)==0) {
      return(datatable(
        data.frame(Message="No routes match your filters."),
        rownames=FALSE,
        options=list(dom="t")
      ))
    }
    
    datatable(
      all %>% mutate(
        Category = case_when(
          Category == "Short"  ~ "<span class='badge short-badge'>Short</span>",
          Category == "Medium" ~ "<span class='badge medium-badge'>Medium</span>",
          Category == "Long"   ~ "<span class='badge long-badge'>Long</span>"
        )
      ),
      escape = FALSE,
      rownames=FALSE,
      selection="single",
      options=list(pageLength=12)
    )
  })
  
  ###################################################
  # SELECTED ROUTE REACTIVE
  ###################################################
  
  selected_route <- reactive({
    req(input$trip_table_rows_selected)
    q2_all()[input$trip_table_rows_selected, ]
  })
  
  ###################################################
  # PER-ROUTE SUMMARY TEXT (ON CLICK)
  ###################################################
  
  output$selected_route_summary <- renderText({
    if (is.null(input$trip_table_rows_selected) || nrow(q2_all()) == 0) {
      return("")
    }
    
    s <- selected_route()
    s <- s[1, ]
    
    route_name   <- s$Route
    category     <- s$Category
    dist_miles   <- s$`Distance (mi)`
    avg_fare     <- s$`Avg Fare ($)`
    avg_pax      <- s$`Avg Passengers (Quarterly)`
    
    paste0(
      "You selected route ", route_name, 
      " (", category, ", ~", dist_miles, " miles). ",
      "Typical average fare is about $", avg_fare,
      " with roughly ", avg_pax, " passengers per quarter."
    )
  })
  
  ###################################################
  # ROUTE DETAILS PANEL (INFO ONLY, NO GRAPHS)
  ###################################################
  
  output$route_details_panel <- renderUI({
    req(selected_route())
    s <- selected_route()
    s <- s[1, ]
    
    route_name <- s$Route
    df_route   <- df %>% filter(route == route_name)
    
    avg_fare <- round(mean(df_route$fare), 2)
    min_fare <- round(min(df_route$fare), 2)
    max_fare <- round(max(df_route$fare), 2)
    avg_pass <- round(mean(df_route$passengers))
    first_yr <- min(df_route$year)
    last_yr  <- max(df_route$year)
    
    box(
      title = paste("Route Details:", route_name),
      width = 12,
      status = "primary",
      solidHeader = TRUE,
      
      # Short summary sentence
      p(
        paste0(
          "This route is classified as ", s$Category,
          " and is about ", s$`Distance (mi)`, " miles long. ",
          "Average fare is around $", avg_fare,
          " (range: $", min_fare, " – $", max_fare,
          ") with roughly ", avg_pass, " passengers per quarter."
        )
      ),
      
      hr(),
      
      # Extra info bullets
      tags$ul(
        tags$li(paste("Years covered in dataset:", first_yr, "–", last_yr)),
        tags$li(paste("Average fare:", paste0("$", avg_fare))),
        tags$li(paste("Minimum recorded fare:", paste0("$", min_fare))),
        tags$li(paste("Maximum recorded fare:", paste0("$", max_fare))),
        tags$li(paste("Average quarterly passengers:", avg_pass)),
        tags$li(paste("Distance:", s$`Distance (mi)`, "miles")),
        tags$li(paste("Category:", s$Category))
      )
    )
  })
  
  ###################################################
  # SUMMARY TEXT (ALL MATCHING ROUTES)
  ###################################################
  
  output$q2_summary_text <- renderText({
    n <- nrow(q2_candidates())
    budget_txt <- paste0("$",input$budget2[1],"–$",input$budget2[2])
    season_txt <- ifelse(input$season2=="Any","any season",input$season2)
    
    if (n==0)
      paste0("No routes found within ",budget_txt," during ",season_txt,".")
    else
      paste0("Showing all routes within ",budget_txt,
             " during ",season_txt," (",n," total matches).")
  })
}

#############################################
# RUN APP
#############################################

shinyApp(ui, server)
