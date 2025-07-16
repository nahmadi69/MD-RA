# --- Load Required Libraries ---
library(shiny)
library(bslib)
library(readxl)
library(dplyr)
library(ggplot2)
library(plotly)
library(tidyverse)
library(reactable)
library(jalcal)
library(lubridate)
library(vistime)
library(shinyWidgets)
library(munsell)

# --- Source External Functions (if any) ---
# source("functions.R") # Uncomment if you have a functions.R file

# --- Define the Custom Animated Theme ---
# This theme is from your second example, providing the visual foundation.
animated_theme <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = "black",
  secondary = "#D4E2D4",
  success = "black",
  info = "#D4E2D4",
  warning = "#f39c12",
  danger = "#e74c3c",
  base_font = font_google("Roboto"),
  heading_font = font_google("Inter")
)

# --- Main UI Definition using fluidPage ---
ui <- fluidPage(
  title = "MD & Regulatory Projects Dashboard", # Sets the browser tab title
  theme = animated_theme,
  
  # --- Custom CSS for Animations and Styling ---
  # Selectors have been updated from '.sidebar' to '.well' to match sidebarPanel
  tags$head(
    tags$style(HTML("
      /* --- General Body and Animations --- */
      body {
        background-color: #ecf0f1; /* Light grey background */
        padding-top: 1rem; /* Add some space at the top */
      }

      @keyframes fadeInSlideUp {
        from { opacity: 0; transform: translateY(10px); }
        to { opacity: 1; transform: translateY(0); }
      }
      @keyframes slideInLeft {
        from { opacity: 0; transform: translateX(-15px); }
        to { opacity: 1; transform: translateX(0); }
      }
      @keyframes fadeIn {
        from { opacity: 0; }
        to { opacity: 1; }
      }

      /* --- Title Card Animation --- */
      .title-card {
        opacity: 0;
        animation: fadeInSlideUp 0.5s ease-out forwards;
        animation-delay: 0.05s; /* Appear first */
        margin-bottom: 1rem;
        background-color: #ffffff;
      }

      /* --- Card Styling & Animation --- */
      .card {
        margin-bottom: 20px;
        border-radius: 10px;
        box-shadow: 0 4px 6px rgba(0, 0, 0, 0.1);
        transition: transform 0.25s ease-out, box-shadow 0.25s ease-out;
        opacity: 0;
        animation: fadeInSlideUp 0.6s ease-out forwards;
        animation-delay: 0.2s; /* Stagger the card appearance */
      }
      .card:hover {
        transform: translateY(-4px);
        box-shadow: 0 6px 12px rgba(0, 0, 0, 0.15);
      }
      .card-header {
        font-weight: bold;
      }

      /* --- Value Box Animation --- */
      .bslib-value-box {
         opacity: 0;
         animation: fadeInSlideUp 0.6s ease-out forwards;
      }
      /* Stagger the value boxes */
      .col-sm-4:nth-child(1) .bslib-value-box { animation-delay: 0.1s; }
      .col-sm-4:nth-child(2) .bslib-value-box { animation-delay: 0.2s; }
      .col-sm-4:nth-child(3) .bslib-value-box { animation-delay: 0.3s; }


      /* --- Sidebar Styling and Animation (Targeting .well) --- */
      .well { /* .well is the class for sidebarPanel */
        background-color: #ffffff !important;
        box-shadow: 0 0 15px rgba(0, 0, 0, 0.1);
        border: none !important; /* Override default border */
        border-radius: 10px;
      }
      /* Animate sidebar elements */
      .well .form-group,
      .well .btn,
      .well hr,
      .well small {
        opacity: 0;
        transform: translateX(-15px);
        animation: slideInLeft 0.5s ease-out forwards;
      }
      /* Stagger the animation for a smoother effect */
      .well .form-group:nth-of-type(1) { animation-delay: 0.1s; }
      .well .form-group:nth-of-type(2) { animation-delay: 0.15s; }
      .well .form-group:nth-of-type(3) { animation-delay: 0.2s; }
      .well .form-group:nth-of-type(4) { animation-delay: 0.25s; }
      .well .form-group:nth-of-type(5) { animation-delay: 0.3s; }
      .well .form-group:nth-of-type(6) { animation-delay: 0.35s; }
      .well .form-group:nth-of-type(7) { animation-delay: 0.4s; }
      .well hr { animation-delay: 0.45s; }
      .well .btn { animation-delay: 0.5s; }
      .well small { animation-delay: 0.55s; }


      /* --- Plotly & Reactable Animation --- */
      .shiny-plotly-output, .rt-table {
        opacity: 0;
        animation: fadeIn 0.7s ease-out forwards;
        animation-delay: 0.4s;
      }

      /* --- Button Styling --- */
       .btn-secondary {
        transition: background-color 0.2s ease, border-color 0.2s ease, transform 0.15s ease;
      }
      .btn-secondary:hover {
        transform: translateY(-2px);
      }
      .btn-secondary:active {
        transform: translateY(0px) scale(0.98);
      }
    "))
  ),
  
  # --- Sidebar Layout ---
  sidebarLayout(
    sidebarPanel(
      # --- Sidebar Content ---
      width = 3, # Using grid layout width (3 out of 12 columns)
      fileInput("file_3", "Upload MD & RA File (.xlsx)", accept = ".xlsx"),
      tags$hr(),
      uiOutput("Project_ID_ui_1"),
      uiOutput("Manufacturer_ui_1"),
      uiOutput("Product_ui_1"),
      uiOutput("Region_ui_1"),
      uiOutput("Country_ui_1"),
      uiOutput("Partner_ui_1"),
      uiOutput("RA_Person_ui_1"),
      actionButton("calcButton_1", "Apply Filters", icon = icon("filter"), class = "btn-secondary w-100"),
      tags$hr(),
      tags$small("Developed by: ", a(href = "mailto:Naserahmadi3002@gmail.com", "Naser Ahmadi"))
    ),
    mainPanel(
      # --- Main Content Area ---
      width = 9,
      
      # --- NEW: Title Card ---
      card(
        class = "title-card", # Class for animation
        h3("MD & Regulatory Projects Dashboard", class = "text-center fw-bold m-0 p-2")
      ),
      
      navset_card_tab(
        id = "main_tabs",
        nav_panel(
          title = "Dashboard",
          icon = icon("dashboard"),
          layout_columns(
            col_widths = c(4, 4, 4),
            value_box(
              title = "Total Projects",
              value = textOutput("total_projects_vb"),
              showcase = icon("briefcase"),
              theme = "info"
            ),
            value_box(
              title = "Submitted Projects",
              value = textOutput("submitted_projects_vb"),
              showcase = icon("check-circle"),
              theme = "info"
            ),
            value_box(
              title = "Approved Projects",
              value = textOutput("approved_projects_vb"),
              showcase = icon("award"),
              theme = "info"
            )
          ),
          layout_columns(
            col_widths = c(6, 6),
            card(
              card_header("Projects by Registration Status"),
              card_body(plotlyOutput("plot_status"))
            ),
            card(
              card_header("Projects by Region"),
              card_body(plotlyOutput("plot_region"))
            )
          ),
          layout_columns(
            col_widths = c(6, 6),
            card(
              card_header("Projects by country"),
              card_body(plotlyOutput("plot_Country"))
            ),
            card(
              card_header("Projects by manufacturer"),
              card_body(plotlyOutput("plot_Manufacturer"))
            )
          ),
          layout_columns(
            col_widths = c(6, 6),
            card(
              card_header("Projects by Product"),
              card_body(plotlyOutput("plot_Product"))
            ),
            card(
              card_header("Projects by partner"),
              card_body(plotlyOutput("plot_Partner"))
            )
          )
        ),
        nav_panel(
          title = "Projects Overview",
          icon = icon("table"),
          card(
            card_header("Project Details"),
            navset_card_underline(
              nav_panel("Gregorian Calendar", reactableOutput("Table_1")),
              nav_panel("Hijri Shamsi Calendar", reactableOutput("Table_11"))
            ),
            card_footer(
              div(class = "d-flex justify-content-end",
                  downloadButton("download1", "Export Gregorian", icon = icon("download"), class = "btn-sm btn-outline-primary"),
                  downloadButton("download11", "Export Hijri", icon = icon("download"), class = "btn-sm btn-outline-primary ms-2")
              )
            )
          )
        ),
        nav_panel(
          title = "Regulatory Documents",
          icon = icon("file-alt"),
          card(
            card_header("Regulatory Document Details"),
            navset_card_underline(
              nav_panel("Gregorian Calendar", reactableOutput("Table_2")),
              nav_panel("Hijri Shamsi Calendar", reactableOutput("Table_22"))
            ),
            card_footer(
              div(class = "d-flex justify-content-end",
                  downloadButton("download2", "Export Gregorian", icon = icon("download"), class = "btn-sm btn-outline-primary"),
                  downloadButton("download22", "Export Hijri", icon = icon("download"), class = "btn-sm btn-outline-primary ms-2")
              )
            )
          )
        ),
        nav_panel(
          title = "Pending Documents",
          icon = icon("hourglass-start"),
          card(
            card_header("Pending Document Details"),
            navset_card_underline(
              nav_panel("Gregorian Calendar", reactableOutput("Table_3")),
              nav_panel("Hijri Shamsi Calendar", reactableOutput("Table_33"))
            ),
            card_footer(
              div(class = "d-flex justify-content-end",
                  downloadButton("download3", "Export Gregorian", icon = icon("download"), class = "btn-sm btn-outline-primary"),
                  downloadButton("download33", "Export Hijri", icon = icon("download"), class = "btn-sm btn-outline-primary ms-2")
              )
            )
          )
        )
      )
    )
  )
)


server <- function(input, output, session) {
  
  data_Projects <-reactive({
    if (is.null(input$file_3)) {
      return(NULL)
    }
    read_xlsx(input$file_3$datapath, sheet = "Projects")  %>% 
      mutate(Estimated_submission_date=ymd(paste0(Estimated_submission_year, "-", Estimated_submission_month, "-", Estimated_submission_day)),
             Estimated_registration_date=ymd(paste0(Estimated_registration_year, "-", Estimated_registration_month, "-", Estimated_registration_day)),
             Share_with_partner_date=ymd(paste0(Share_with_partner_year, "-", Share_with_partner_month, "-", Share_with_partner_day)),
             Real_submission_date=ymd(paste0(Real_submission_year, "-", Real_submission_month, "-", Real_submission_day)),
             Real_registration_date=ymd(paste0(Real_registration_year, "-", Real_registration_month, "-", Real_registration_day)),
             Expiry_registration_date=ymd(paste0(Expiry_registration_year, "-", Expiry_registration_month, "-", Expiry_registration_day))) %>% 
      select("Project_ID","Manufacturer","Product","Country","Region","Partner","RA_Person","Project_type","Estimated_submission_date"   
             ,"Estimated_registration_date","Share_with_partner_date","Partner_feedback","Real_submission_date","Registration_result"
             ,"Real_registration_date","Expiry_registration_date") %>% filter(!is.na(Project_ID))
  })
  data_RA <- reactive({
    if (is.null(input$file_3)) {
      return(NULL)
    }
    read_xlsx(input$file_3$datapath, sheet = "Regulatory_document")%>% 
      mutate(Request_date=ymd(paste0(Request_year, "-", Request_month, "-", Request_day)),
             Deadline_date=ymd(paste0(Deadline_year, "-",Deadline_month, "-",Deadline_day)),
             Reception_date=ymd(paste0(Reception_year, "-",Reception_month, "-",Reception_day))) %>% 
      select("Project_ID","Requested_file","Request_date","Deadline_date","Reception_date") %>% filter(!is.na(Project_ID))
  })
  data_Pending <- reactive({
    if (is.null(input$file_3)) {
      return(NULL)
    }
    read_xlsx(input$file_3$datapath, sheet = "Remaining_document") %>% 
      mutate(Recivieng_request_date=ymd(paste0(Recivieng_request_year, "-",Recivieng_request_month, "-",Recivieng_request_day)),
             Deadline_date=ymd(paste0(Deadline_year, "-",Deadline_month, "-",Deadline_day)),
             Reception_date=ymd(paste0(Reception_year, "-",Reception_month, "-",Reception_day)))%>% 
      select("Project_ID","Request_type","Document_type","Recivieng_request_date","Deadline_date","Reception_date") %>%
      filter(!is.na(Project_ID))
  })
  
  
  Project_ID_1 <- reactive({
    req(data_Projects())
    unique(data_Projects()[["Project_ID"]])
  })
  output$Project_ID_ui_1 <- renderUI({
    req(Project_ID_1())
    selectInput("Project_ID_1", "Please select the project id", choices = c("All projects",Project_ID_1()),multiple = TRUE, selected ="All projects")
  })
  data_1 <- reactive({
    req(data_Projects())
    d_filtered <- data_Projects()
    
    if (!is.null(input$Project_ID_1) && !("All projects" %in% input$Project_ID_1)) {
      d_filtered <- d_filtered %>% filter(Project_ID %in% input$Project_ID_1)
    }
    return(data.frame(d_filtered))
  })
  data_2 <- reactive({
    req(data_RA())
    d_filtered <- data_RA()
    
    if (!is.null(input$Project_ID_1) && !("All projects" %in% input$Project_ID_1)) {
      d_filtered <- d_filtered %>% filter(Project_ID %in% data_1()$Project_ID)
    }
    return(data.frame(d_filtered))
  })
  data_3 <- reactive({
    req(data_Pending())
    d_filtered <- data_Pending()
    
    if (!is.null(input$Project_ID_1) && !("All projects" %in% input$Project_ID_1)) {
      d_filtered <- d_filtered %>% filter(Project_ID %in% data_1()$Project_ID)
    }
    return(data.frame(d_filtered))
  })
  
  
  Manufacturer_1 <- reactive({
    req(data_1())
    unique(data_1()[["Manufacturer"]])
  })
  output$Manufacturer_ui_1 <- renderUI({
    req(Manufacturer_1())
    selectInput("Manufacturer_1", "Please select the Manufacturer", choices = c("All manufacturers",Manufacturer_1()),multiple = TRUE, selected ="All manufacturers")
  })
  data_11 <- reactive({
    req(data_1())
    d_filtered <- data_1()
    
    if (!is.null(input$Manufacturer_1) && !("All manufacturers" %in% input$Manufacturer_1)) {
      d_filtered <- d_filtered %>% filter(Manufacturer %in% input$Manufacturer_1)
    }
    return(data.frame(d_filtered))
  })
  data_22 <- reactive({
    req(data_2(),data_11())
    d_filtered <- data_2()
    
    if (!is.null(input$Manufacturer_1) && !("All manufacturers" %in% input$Manufacturer_1)) {
      d_filtered <- d_filtered %>% filter(Project_ID %in% unique(data_11()[["Project_ID"]]))
    }
    return(data.frame(d_filtered))
  })
  data_33 <- reactive({
    req(data_3(),data_11())
    d_filtered <- data_3()
    
    if (!is.null(input$Manufacturer_1) && !("All manufacturers" %in% input$Manufacturer_1)) {
      d_filtered <- d_filtered %>% filter(Project_ID %in% unique(data_11()[["Project_ID"]]))
    }
    return(data.frame(d_filtered))
  })
  
  Product_1 <- reactive({
    req(data_11())
    unique(data_11()[["Product"]])
  })
  output$Product_ui_1 <- renderUI({
    req(Product_1())
    selectInput("Product_1", "Please select the Product", choices = c("All Products",Product_1()),multiple = TRUE, selected ="All Products")
  })
  data_111 <- reactive({
    req(data_11())
    d_filtered <- data_11()
    
    if (!is.null(input$Product_1) && !("All Products" %in% input$Product_1)) {
      d_filtered <- d_filtered %>% filter(Product %in% input$Product_1)
    }
    return(data.frame(d_filtered))
  })
  data_222 <- reactive({
    req(data_22(),data_111())
    d_filtered <- data_22()
    
    if (!is.null(input$Product_1) && !("All Products" %in% input$Product_1)) {
      d_filtered <- d_filtered %>% filter(Project_ID %in% unique(data_111()[["Project_ID"]]))
    }
    return(data.frame(d_filtered))
  })
  data_333 <- reactive({
    req(data_33(),data_111())
    d_filtered <- data_33()
    
    if (!is.null(input$Product_1) && !("All Products" %in% input$Product_1)) {
      d_filtered <- d_filtered %>% filter(Project_ID %in% unique(data_111()[["Project_ID"]]))
    }
    return(data.frame(d_filtered))
  })
  
  
  Region_1 <- reactive({
    req(data_111())
    unique(data_111()[["Region"]])
  })
  output$Region_ui_1 <- renderUI({
    req(Region_1())
    selectInput("Region_1", "Please select the Region", choices = c("All Regions",Region_1()),multiple = TRUE, selected ="All Regions")
  })
  data_1111_P <- reactive({
    req(data_111())
    d_filtered <- data_111()
    
    if (!is.null(input$Region_1) && !("All Regions" %in% input$Region_1)) {
      d_filtered <- d_filtered %>% filter(Region %in% input$Region_1)
    }
    return(data.frame(d_filtered))
  })
  data_2222_P <- reactive({
    req(data_222(),data_1111_P())
    d_filtered <- data_222()
    
    if (!is.null(input$Region_1) && !("All Regions" %in% input$Region_1)) {
      d_filtered <- d_filtered %>% filter(Project_ID %in% unique(data_1111_P()[["Project_ID"]]))
    }
    return(data.frame(d_filtered))
  })
  data_3333_P <- reactive({
    req(data_333(),data_1111_P())
    d_filtered <- data_333()
    
    if (!is.null(input$Region_1) && !("All Regions" %in% input$Region_1)) {
      d_filtered <- d_filtered %>% filter(Project_ID %in% unique(data_1111_P()[["Project_ID"]]))
    }
    return(data.frame(d_filtered))
  })
  
  
  Country_1 <- reactive({
    req(data_1111_P())
    unique(data_1111_P()[["Country"]])
  })
  output$Country_ui_1 <- renderUI({
    req(Country_1())
    selectInput("Country_1", "Please select the Country", choices = c("All Countries",Country_1()),multiple = TRUE, selected ="All Countries")
  })
  data_1111 <- reactive({
    req(data_1111_P())
    d_filtered <- data_1111_P()
    
    if (!is.null(input$Country_1) && !("All Countries" %in% input$Country_1)) {
      d_filtered <- d_filtered %>% filter(Country %in% input$Country_1)
    }
    return(data.frame(d_filtered))
  })
  data_2222 <- reactive({
    req(data_2222_P(),data_1111())
    d_filtered <- data_2222_P()
    
    if (!is.null(input$Country_1) && !("All Countries" %in% input$Country_1)) {
      d_filtered <- d_filtered %>% filter(Project_ID %in% unique(data_1111()[["Project_ID"]]))
    }
    return(data.frame(d_filtered))
  })
  data_3333 <- reactive({
    req(data_3333_P(),data_1111())
    d_filtered <- data_3333_P()
    
    if (!is.null(input$Country_1) && !("All Countries" %in% input$Country_1)) {
      d_filtered <- d_filtered %>% filter(Project_ID %in% unique(data_1111()[["Project_ID"]]))
    }
    return(data.frame(d_filtered))
  })
  
  
  Partner_1 <- reactive({
    req(data_1111())
    unique(data_1111()[["Partner"]])
  })
  output$Partner_ui_1 <- renderUI({
    req(Partner_1())
    selectInput("Partner_1", "Please select the Partner", choices = c("All Partners",Partner_1()),multiple = TRUE, selected ="All Partners")
  })
  data_11111 <- reactive({
    req(data_1111())
    d_filtered <- data_1111()
    
    if (!is.null(input$Partner_1) && !("All Partners" %in% input$Partner_1)) {
      d_filtered <- d_filtered %>% filter(Partner %in% input$Partner_1)
    }
    return(data.frame(d_filtered))
  })
  data_22222 <- reactive({
    req(data_2222(),data_11111())
    d_filtered <- data_2222()
    
    if (!is.null(input$Country_1) && !("All Countries" %in% input$Country_1)) {
      d_filtered <- d_filtered %>% filter(Project_ID %in% unique(data_11111()[["Project_ID"]]))
    }
    return(data.frame(d_filtered))
  })
  data_33333 <- reactive({
    req(data_3333(),data_11111())
    d_filtered <- data_3333()
    
    if (!is.null(input$Country_1) && !("All Countries" %in% input$Country_1)) {
      d_filtered <- d_filtered %>% filter(Project_ID %in% unique(data_11111()[["Project_ID"]]))
    }
    return(data.frame(d_filtered))
  })
  
  RA_Person_1 <- reactive({
    req(data_11111())
    unique(data_11111()[["RA_Person"]])
  })
  output$RA_Person_ui_1 <- renderUI({
    req(RA_Person_1())
    selectInput("RA_Person_1", "Please select the RA Person", choices = c("All RA Persons",RA_Person_1()),multiple = TRUE, selected ="All RA Persons")
  })
  
  data_Projects_1 <- eventReactive(input$calcButton_1,{
    req(data_11111())
    d_filtered <- data_11111()
    
    if (!is.null(input$RA_Person_1) && !("All RA Persons" %in% input$RA_Person_1)) {
      d_filtered <- d_filtered %>% filter(RA_Person %in% input$RA_Person_1)
    }
    return(data.frame(d_filtered))
  }, ignoreNULL = FALSE)
  data_RA_1 <- eventReactive(input$calcButton_1,{
    req(data_22222(),data_Projects_1())
    d_filtered <- data_22222()
    if (!is.null(input$RA_Person_1) && !("All RA Persons" %in% input$RA_Person_1)) {
      
      d_filtered <- d_filtered %>% filter(Project_ID %in% unique(data_Projects_1()[["Project_ID"]]))
    }
    return(data.frame(d_filtered))
    
  }, ignoreNULL = FALSE)
  data_Pending_1 <- eventReactive(input$calcButton_1,{
    req(data_33333(),data_Projects_1())
    d_filtered <- data_33333()
    if (!is.null(input$RA_Person_1) && !("All RA Persons" %in% input$RA_Person_1)) {
      
      d_filtered <- d_filtered %>% filter(Project_ID %in% unique(data_Projects_1()[["Project_ID"]]))
    }
    return(data.frame(d_filtered))
    
  }, ignoreNULL = FALSE)
  
  
  
  
  # --- KPI Card Logic ---
  output$total_projects_vb <- renderText({
    req(data_Projects_1())
    nrow(data_Projects_1())
  })
  
  output$submitted_projects_vb <- renderText({
    req(data_Projects_1())
    data_Projects_1() %>% 
      filter(!is.na(Real_submission_date)) %>% 
      nrow()
  })
  
  output$approved_projects_vb <- renderText({
    req(data_Projects_1())
    data_Projects_1() %>% 
      filter(Registration_result == "Approved") %>% 
      nrow()
  })
  
  # --- Chart Logic ---
  output$plot_status <- renderPlotly({
    req(data_Projects_1())
    
    p_data <- data_Projects_1() %>%
      count(Registration_result, name = "count") %>%
      mutate(Registration_result = fct_reorder(coalesce(Registration_result, "Unspecified"), count))
    
    p <- plot_ly(
      p_data, 
      labels = ~Registration_result, 
      values = ~count, 
      type = "pie",
      textposition = 'inside',
      textinfo = 'percent+label',
      hoverinfo = 'text',
      text = ~paste(count, "projects"),
      marker = list(colors = RColorBrewer::brewer.pal(n = nrow(p_data), name = "Set3")) # Optional: for custom colors
    ) %>%
      layout(
        title = NULL,
        xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
        yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
        legend = list(orientation = "h", x = 0, y = -0.1) # Optional: adjust legend position
      )
    
    p
  })
  
  output$plot_region <- renderPlotly({
    req(data_Projects_1())
    p_data <- data_Projects_1() %>%
      group_by(Region) %>%
      summarise(
        total_count = n(),
        approved_count = sum(Registration_result == "Approved", na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      mutate(
        Region = fct_reorder(coalesce(Region, "N/A"), total_count)
      )
    
    p <- ggplot(p_data, aes(y = Region,
                            text = paste("Region:", Region,
                                         "<br>Total Projects:", total_count,
                                         "<br>Approved Projects:", approved_count))) +
      
      geom_col(aes(x = total_count), fill = "#a6bddb", alpha = 0.7) +
      
      geom_col(aes(x = approved_count), fill = "#2b8cbe") +
      
      labs(x = "Number of Projects", y = "Region", title = NULL) +
      theme_minimal() +
      theme(legend.position = "none") # Hide the legend
    
    ggplotly(p, tooltip = "text")
  })  
  
  output$plot_Country <- renderPlotly({
    req(data_Projects_1())
    
    # --- Data Preparation and Sorting ---
    p_data <- data_Projects_1() %>%
      group_by(Country) %>%
      summarise(
        total_count = n(),
        approved_count = sum(Registration_result == "Approved", na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      # --- Select the Top 10 Countries ---
      slice_max(order_by = total_count, n = 10) %>%
      
      # Reorder the filtered countries for plotting
      mutate(
        Country = fct_reorder(coalesce(Country, "N/A"), total_count)
      )
    
    # --- ggplot object ---
    p <- ggplot(p_data, aes(y = Country,
                            text = paste("Country:", Country,
                                         "<br>Total Projects:", total_count,
                                         "<br>Approved Projects:", approved_count))) +
      geom_col(aes(x = total_count), fill = "#a6bddb", alpha = 0.7) +
      geom_col(aes(x = approved_count), fill = "#2b8cbe") +
      labs(x = "Number of Projects", y = "Country") +
      theme_minimal() +
      theme(legend.position = "none")
    
    # --- Convert to Plotly ---
    ggplotly(p, tooltip = "text")
  })

  output$plot_Manufacturer <- renderPlotly({
    req(data_Projects_1())
    
    p_data <- data_Projects_1() %>%
      count(Manufacturer, name = "count") %>%
      mutate(Manufacturer = fct_reorder(coalesce(Manufacturer, "Unspecified"), count))
    
    p <- plot_ly(
      p_data, 
      labels = ~Manufacturer, 
      values = ~count, 
      type = "pie",
      textposition = 'inside',
      textinfo = 'percent+label',
      hoverinfo = 'text',
      text = ~paste(count, "projects"),
      marker = list(colors = RColorBrewer::brewer.pal(n = nrow(p_data), name = "Set3")) # Optional: for custom colors
    ) %>%
      layout(
        title = NULL,
        xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
        yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
        legend = list(orientation = "h", x = 0, y = -0.1) # Optional: adjust legend position
      )
    
    p
  })
  
  output$plot_Product <- renderPlotly({
    req(data_Projects_1())
    
    # --- Data Preparation and Sorting ---
    p_data <- data_Projects_1() %>%
      group_by(Product) %>%
      summarise(
        total_count = n(),
        approved_count = sum(Registration_result == "Approved", na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      # --- Select the Top 10 Countries ---
      slice_max(order_by = total_count, n = 10) %>%
      
      # Reorder the filtered countries for plotting
      mutate(
        Product = fct_reorder(coalesce(Product, "N/A"), total_count)
      )
    
    # --- ggplot object ---
    p <- ggplot(p_data, aes(y = Product,
                            text = paste("Product:", Product,
                                         "<br>Total Projects:", total_count,
                                         "<br>Approved Projects:", approved_count))) +
      geom_col(aes(x = total_count), fill = "#a6bddb", alpha = 0.7) +
      geom_col(aes(x = approved_count), fill = "#2b8cbe") +
      labs(x = "Number of Projects", y = "Product") +
      theme_minimal() +
      theme(legend.position = "none")
    
    # --- Convert to Plotly ---
    ggplotly(p, tooltip = "text")
  })
  
  output$plot_Partner <- renderPlotly({
    req(data_Projects_1())
    
    # --- Data Preparation and Sorting ---
    p_data <- data_Projects_1() %>%
      group_by(Partner) %>%
      summarise(
        total_count = n(),
        approved_count = sum(Registration_result == "Approved", na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      # --- Select the Top 10 Countries ---
      slice_max(order_by = total_count, n = 10) %>%
      
      # Reorder the filtered countries for plotting
      mutate(
        Partner = fct_reorder(coalesce(Partner, "N/A"), total_count)
      )
    
    # --- ggplot object ---
    p <- ggplot(p_data, aes(y = Partner,
                            text = paste("Partner:", Partner,
                                         "<br>Total Projects:", total_count,
                                         "<br>Approved Projects:", approved_count))) +
      geom_col(aes(x = total_count), fill = "#a6bddb", alpha = 0.7) +
      geom_col(aes(x = approved_count), fill = "#2b8cbe") +
      labs(x = "Number of Projects", y = "Partner") +
      theme_minimal() +
      theme(legend.position = "none")
    
    # --- Convert to Plotly ---
    ggplotly(p, tooltip = "text")
  })
  
    
  # --- Tables ---
  
  d1=reactive({
    req(data_Projects_1())
    d=data_Projects_1() %>%  relocate(Registration_result,.after =Real_registration_date )
    return(d)
  })
  output$Table_1 <- renderReactable({
    req(d1())
    
    reactable(
      d1(),
      pagination = TRUE,
      defaultPageSize = 15,
      fullWidth=TRUE,
      style = list(
        fontSize = 12,
        fontFamily = "Arial",
        border = "1px solid #ddd"
      )
      ,
      theme = reactableTheme(
        headerStyle = list(
          "&:hover[aria-sort]" = list(background = "hsl(0, 0%, 96%)"),
          "&[aria-sort='ascending'], &[aria-sort='descending']" = list(background = "hsl(0, 0%, 96%)"),
          borderColor = "blue"
        )
      ),
      columns = list(
        Estimated_submission_date = colDef(
          name = htmltools::HTML("Estimated submission date"),
          minWidth = 100,
          align = "left",
          style = function(value, index) {
            Real_submission_date = d1()[index, "Real_submission_date"]
            if (is.na(Real_submission_date)) {
              if (is.na(value)) {
                list(background = "#FFFFFF")
              } else if (value-today() < 0) {
                list(background = "#FF0025")
              } else if (value-today() <= 7) {
                list(background = "orange")
              } else if (value-today() <= 30) {
                list(background = "yellow")
              } else {
                list(background = "white")
              }
            } else {
              list(background = "white")
            }
          },
          class = "border-right"
        ),
        Real_submission_date= colDef(
          name = htmltools::HTML("Real submission date"),
          minWidth = 100,
          align = "left",
          style = function(value, index) {
            Estimated_submission_date = d1()[index, "Estimated_submission_date"]
            if (is.na(value)) {
              list(background = "#FFFFFF")
            } else if (value <= Estimated_submission_date) {
              list(background = "lightgreen")
            } else {
              list(background = "#FF0000")
            }
          },
          class = "border-right"
        ),
        Estimated_registration_date = colDef(
          name = htmltools::HTML("Estimated registration date"),
          minWidth = 100,
          align = "left",
          style = function(value, index) {
            Real_registration_date = d1()[index, "Real_registration_date"]
            if (is.na(Real_registration_date)) {
              if (is.na(value)) {
                list(background = "#FFFFFF")
              } else if (value-today() < 0) {
                list(background = "#FF0025")
              } else if (value-today() <= 7) {
                list(background = "orange")
              } else if (value-today() <= 30) {
                list(background = "yellow")
              } else {
                list(background = "white")
              }
            } else {
              list(background = "white")
            }
          },
          class = "border-right"
        ),
        Real_registration_date= colDef(
          name = htmltools::HTML("Real registration date"),
          minWidth = 100,
          align = "left",
          style = function(value, index) {
            Estimated_registration_date = d1()[index, "Estimated_registration_date"]
            if (is.na(value)) {
              list(background = "#FFFFFF")
            } else if (value <= Estimated_registration_date) {
              list(background = "lightgreen")
            } else {
              list(background = "#FF0000")
            }
          },
          class = "border-right"
        ),
        Expiry_registration_date = colDef(
          name = htmltools::HTML("Expiry registration date"),
          align = "left",
          minWidth = 100,
          style = function(value) {
            
            if (is.na(value)) {
              list(background = "#FFFFFF")
            } else if (value-today() < 180) {
              list(background = "#FF0025")
            } else if (value-today() <= 270) {
              list(background = "orange")
            } else if (value-today() <= 365) {
              list(background = "yellow")
            } else {
              list(background = "white")
            }
          },
          class = "border-right"
        ),
        Project_ID = colDef(
          name = htmltools::HTML("Project ID"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        ),
        RA_Person = colDef(
          name = htmltools::HTML("RA Person"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        ),
        Project_type = colDef(
          name = htmltools::HTML("Project type"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        ),
        Registration_result = colDef(
          name = htmltools::HTML("Registration result"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        ),
        Partner_feedback = colDef(
          name = htmltools::HTML("Partner feedback"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        ),
        Share_with_partner_date = colDef(
          name = htmltools::HTML("Share with partner date"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        )
      )
    )
  })
  output$download1 <- downloadHandler(
    filename = function() {
      paste("Overall information (The Calender set on Gregorian)-", Sys.Date(), ".csv", sep="")
    },
    content = function(file) {
      write.csv(d1() , file, row.names = FALSE)
    }
  )
  
  d11=reactive({
    req(data_Projects_1())
    d <- data_Projects_1() %>% 
      mutate(
        Estimated_submission_date_sh = f(Estimated_submission_date),
        Estimated_registration_date_sh = f(Estimated_registration_date),
        Share_with_partner_date_sh = f(Share_with_partner_date),
        Real_submission_date_sh = f(Real_submission_date),
        Real_registration_date_sh = f(Real_registration_date),
        Expiry_registration_date_sh = f(Expiry_registration_date)
      ) %>%
      relocate(Partner_feedback,.after =Share_with_partner_date_sh ) %>% 
      relocate(Registration_result,.after =Real_registration_date_sh )
    return(d)
  })
  output$Table_11 <- renderReactable({
    req(d11())
    
    reactable(d11(),
              pagination = TRUE,
              defaultPageSize = 15,
              fullWidth = TRUE,
              style = list(
                fontSize = 12,
                fontFamily = "Arial",
                border = "1px solid #ddd"
              ),
              theme = reactableTheme(
                headerStyle = list(
                  "&:hover[aria-sort]" = list(background = "hsl(0, 0%, 96%)"),
                  "&[aria-sort='ascending'], &[aria-sort='descending']" = list(background = "hsl(0, 0%, 96%)"),
                  borderColor = "blue"
                )
              ),
              columns = list(
                Estimated_submission_date_sh = colDef(
                  name = htmltools::HTML("Estimated submission date"),
                  minWidth = 100,
                  align = "left",
                  style = function(value, index) {
                    Real_submission_date = d11()[index, "Real_submission_date"]
                    Estimated_submission_date = d11()[index, "Estimated_submission_date"]
                    if (is.na(Real_submission_date)) {
                      if (is.na(Estimated_submission_date)) {
                        list(background = "#FFFFFF")
                      } else if (Estimated_submission_date - today() < 0) {
                        list(background = "#FF0025")
                      } else if (Estimated_submission_date - today() <= 7) {
                        list(background = "orange")
                      } else if (Estimated_submission_date - today() <= 30) {
                        list(background = "yellow")
                      } else {
                        list(background = "white")
                      }
                    } else {
                      list(background = "white")
                    }
                  },
                  class = "border-right"
                ),
                Real_submission_date_sh = colDef(
                  name = htmltools::HTML("Real submission date"),
                  minWidth = 100,
                  align = "left",
                  style = function(value, index) {
                    Estimated_submission_date = d11()[index, "Estimated_submission_date"]
                    Real_submission_date = d11()[index, "Real_submission_date"]
                    if (is.na(value)) {
                      list(background = "#FFFFFF")
                    } else if (Real_submission_date <= Estimated_submission_date) {
                      list(background = "lightgreen")
                    } else {
                      list(background = "#FF0000")
                    }
                  },
                  class = "border-right"
                ),
                Estimated_registration_date_sh = colDef(
                  name = htmltools::HTML("Estimated registration date"),
                  minWidth = 100,
                  align = "left",
                  style = function(value, index) {
                    Real_registration_date = d11()[index, "Real_registration_date"]
                    Estimated_registration_date = d11()[index, "Estimated_registration_date"]
                    if (is.na(Real_registration_date)) {
                      if (is.na(Estimated_registration_date)) {
                        list(background = "#FFFFFF")
                      } else if (Estimated_registration_date - today() < 0) {
                        list(background = "#FF0025")
                      } else if (Estimated_registration_date - today() <= 7) {
                        list(background = "orange")
                      } else if (Estimated_registration_date - today() <= 30) {
                        list(background = "yellow")
                      } else {
                        list(background = "white")
                      }
                    } else {
                      list(background = "white")
                    }
                  },
                  class = "border-right"
                ),
                Real_registration_date_sh = colDef(
                  name = htmltools::HTML("Real registration date"),
                  minWidth = 100,
                  align = "left",
                  style = function(value, index) {
                    Estimated_registration_date = d11()[index, "Estimated_registration_date"]
                    Real_registration_date = d11()[index, "Real_registration_date"]
                    if (is.na(Real_registration_date)) {
                      list(background = "#FFFFFF")
                    } else if ((Real_registration_date) <= (Estimated_registration_date)) {
                      list(background = "lightgreen")
                    } else {
                      list(background = "#FF0000")
                    }
                  },
                  class = "border-right"
                ),
                Expiry_registration_date_sh = colDef(
                  name = htmltools::HTML("Expiry registration date"),
                  align = "left",
                  minWidth = 100,
                  style = function(value, index) {
                    Expiry_registration_date = d11()[index, "Expiry_registration_date"]
                    if (is.na(Expiry_registration_date)) {
                      list(background = "#FFFFFF")
                    } else if ((Expiry_registration_date) - today() < 180) {
                      list(background = "#FF0025")
                    } else if ((Expiry_registration_date) - today() <= 270) {
                      list(background = "orange")
                    } else if ((Expiry_registration_date) - today() <= 365) {
                      list(background = "yellow")
                    } else {
                      list(background = "white")
                    }
                  },
                  class = "border-right"
                ),
                Project_ID = colDef(
                  name = htmltools::HTML("Project ID"),
                  minWidth = 100,
                  align = "left",
                  class = "border-right"
                ),
                RA_Person = colDef(
                  name = htmltools::HTML("RA Person"),
                  minWidth = 100,
                  align = "left",
                  class = "border-right"
                ),
                Project_type = colDef(
                  name = htmltools::HTML("Project type"),
                  minWidth = 100,
                  align = "left",
                  class = "border-right"
                ),
                Registration_result = colDef(
                  name = htmltools::HTML("Registration result"),
                  minWidth = 100,
                  align = "left",
                  class = "border-right"
                ),
                Partner_feedback = colDef(
                  name = htmltools::HTML("Partner feedback"),
                  minWidth = 100,
                  align = "left",
                  class = "border-right"
                ),
                Share_with_partner_date_sh = colDef(
                  name = htmltools::HTML("Share with partner date"),
                  minWidth = 100,
                  align = "left",
                  class = "border-right"
                ),
                Estimated_submission_date = colDef(
                  show=FALSE
                ),
                Estimated_registration_date = colDef(
                  show=FALSE
                ),
                Share_with_partner_date = colDef(
                  show=FALSE
                ),
                Real_submission_date = colDef(
                  show=FALSE
                ),
                Real_registration_date = colDef(
                  show=FALSE
                ),
                Expiry_registration_date = colDef(
                  show=FALSE
                )
              )
    )
  })
  output$download11 <- downloadHandler(
    filename = function() {
      paste("Overall information (The Calender set on Hijri Shamsi)-", Sys.Date(), ".csv", sep="")
    },
    content = function(file) {
      write.csv(d11() , file, row.names = FALSE)
    }
  )
  
  d2=reactive({
    req(data_RA_1())
    d <- data_RA_1() %>% left_join(data_Projects_1() %>% 
                                     select(Project_ID,Share_with_partner_date))
    return(d)
  })
  output$Table_2 <- renderReactable({
    req(d2())
    data_RA_1=d2()
    reactable(
      data_RA_1,
      pagination = TRUE,
      defaultPageSize = 15,
      fullWidth=TRUE,
      style = list(
        fontSize = 12,
        fontFamily = "Arial",
        border = "1px solid #ddd"
      )
      ,
      theme = reactableTheme(
        headerStyle = list(
          "&:hover[aria-sort]" = list(background = "hsl(0, 0%, 96%)"),
          "&[aria-sort='ascending'], &[aria-sort='descending']" = list(background = "hsl(0, 0%, 96%)"),
          borderColor = "blue"
        )
      ),
      columns = list(
        Deadline_date = colDef(
          name = htmltools::HTML("Deadline date"),
          minWidth = 100,
          align = "left",
          style = function(value, index) {
            Reception_date = data_RA_1[index, "Reception_date"]
            if (is.na(Reception_date)) {
              if (is.na(value)) {
                list(background = "#FFFFFF")
              } else if (value-today() < 0) {
                list(background = "#FF0025")
              } else if (value-today() <= 7) {
                list(background = "orange")
              } else if (value-today() <= 30) {
                list(background = "yellow")
              } else {
                list(background = "white")
              }
            } else {
              list(background = "white")
            }
          },
          class = "border-right"
        ),
        Reception_date= colDef(
          name = htmltools::HTML("Reception date"),
          minWidth = 100,
          align = "left",
          style = function(value, index) {
            Deadline_date = data_RA_1[index, "Deadline_date"]
            if (is.na(value)) {
              list(background = "#FFFFFF")
            } else if (value <= Deadline_date) {
              list(background = "lightgreen")
            } else {
              list(background = "#FF0000")
            }
          },
          class = "border-right"
        ),
        Share_with_partner_date = colDef(
          name = htmltools::HTML("Share with partner date"),
          minWidth = 100,
          align = "left",
          style = function(value, index) {
            Reception_date = data_RA_1[index, "Reception_date"]
            if (is.na(value)) {
              list(background = "#FFFFFF")
            } else if (value-Reception_date == 0) {
              list(background = "lightgreen")
            } else if (value-Reception_date <= 3) {
              list(background = "yellow")
            } else if (value-Reception_date <= 7) {
              list(background = "orange")
            } else if(value-Reception_date > 7){
              list(background = "#FF0025")
            }
          },
          class = "border-right"
        ),
        Project_ID = colDef(
          name = htmltools::HTML("Project ID"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        ),
        Requested_file = colDef(
          name = htmltools::HTML("Requested file"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        ),
        Request_date = colDef(
          name = htmltools::HTML("Request date"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        )
        
      )
    )
  })
  output$download2 <- downloadHandler(
    filename = function() {
      paste("Regulatory donuments (The Calender set on Gregorian)-", Sys.Date(), ".csv", sep="")
    },
    content = function(file) {
      write.csv(d2() , file, row.names = FALSE)
    }
  )
  
  d22=reactive({
    req(data_RA_1())
    d <- data_RA_1() %>% left_join(data_Projects_1() %>%
                                     select(Project_ID,Share_with_partner_date))%>%
      mutate(Request_date_sh=f(Request_date),
             Deadline_date_sh=f(Deadline_date),
             Reception_date_sh=f(Reception_date),
             Share_with_partner_date_sh=f(Share_with_partner_date))
    return(d)
  })
  output$Table_22 <- renderReactable({
    req(d22())
    data_RA_1=d22()
    reactable(
      data_RA_1,
      pagination = TRUE,
      defaultPageSize = 15,
      fullWidth=TRUE,
      style = list(
        fontSize = 12,
        fontFamily = "Arial",
        border = "1px solid #ddd"
      )
      ,
      theme = reactableTheme(
        headerStyle = list(
          "&:hover[aria-sort]" = list(background = "hsl(0, 0%, 96%)"),
          "&[aria-sort='ascending'], &[aria-sort='descending']" = list(background = "hsl(0, 0%, 96%)"),
          borderColor = "blue"
        )
      ),
      columns = list(
        Deadline_date_sh = colDef(
          name = htmltools::HTML("Deadline date"),
          minWidth = 100,
          align = "left",
          style = function(value, index) {
            Reception_date = data_RA_1[index, "Reception_date"]
            Deadline_date = data_RA_1[index, "Deadline_date"]
            if (is.na(Reception_date)) {
              if (is.na(Deadline_date)) {
                list(background = "#FFFFFF")
              } else if (Deadline_date-today() < 0) {
                list(background = "#FF0025")
              } else if (Deadline_date-today() <= 7) {
                list(background = "orange")
              } else if (Deadline_date-today() <= 30) {
                list(background = "yellow")
              } else {
                list(background = "white")
              }
            } else {
              list(background = "white")
            }
          },
          class = "border-right"
        ),
        Reception_date_sh= colDef(
          name = htmltools::HTML("Reception date"),
          minWidth = 100,
          align = "left",
          style = function(value, index) {
            Deadline_date = data_RA_1[index, "Deadline_date"]
            Reception_date = data_RA_1[index, "Reception_date"]
            if (is.na(Reception_date)) {
              list(background = "#FFFFFF")
            } else if (Reception_date <= Deadline_date) {
              list(background = "lightgreen")
            } else {
              list(background = "#FF0000")
            }
          },
          class = "border-right"
        ),
        Share_with_partner_date_sh = colDef(
          name = htmltools::HTML("Share with partner date"),
          minWidth = 100,
          align = "left",
          style = function(value, index) {
            Reception_date = data_RA_1[index, "Reception_date"]
            Share_with_partner_date = data_RA_1[index, "Share_with_partner_date"]
            if (is.na(Share_with_partner_date)) {
              list(background = "#FFFFFF")
            } else if (Share_with_partner_date-Reception_date == 0) {
              list(background = "lightgreen")
            } else if (Share_with_partner_date-Reception_date <= 3) {
              list(background = "yellow")
            } else if (Share_with_partner_date-Reception_date <= 7) {
              list(background = "orange")
            } else if(Share_with_partner_date-Reception_date > 7){
              list(background = "#FF0025")
            }
          },
          class = "border-right"
        ),
        Project_ID = colDef(
          name = htmltools::HTML("Project ID"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        ),
        Requested_file = colDef(
          name = htmltools::HTML("Requested file"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        ),
        Request_date_sh = colDef(
          name = htmltools::HTML("Request date"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        ),
        Request_date = colDef(
          show=FALSE
        ),
        Deadline_date = colDef(
          show=FALSE
        ),
        Reception_date = colDef(
          show=FALSE
        ),
        Share_with_partner_date = colDef(
          show=FALSE
        )
        
      )
    )
  })
  output$download22 <- downloadHandler(
    filename = function() {
      paste("Regulatory donuments (The Calender set on Hijri Shamsi)-", Sys.Date(), ".csv", sep="")
    },
    content = function(file) {
      write.csv(d22() , file, row.names = FALSE)
    }
  )
  
  d3=reactive({
    req(data_Pending_1())
    d <- data_Pending_1() 
    return(d)
  })
  output$Table_3 <- renderReactable({
    req(d3())
    d=d3()
    reactable(
      d,
      pagination = TRUE,
      defaultPageSize = 15,
      fullWidth=TRUE,
      style = list(
        fontSize = 12,
        fontFamily = "Arial",
        border = "1px solid #ddd"
      )
      ,
      theme = reactableTheme(
        headerStyle = list(
          "&:hover[aria-sort]" = list(background = "hsl(0, 0%, 96%)"),
          "&[aria-sort='ascending'], &[aria-sort='descending']" = list(background = "hsl(0, 0%, 96%)"),
          borderColor = "blue"
        )
      ),
      columns = list(
        Deadline_date = colDef(
          name = htmltools::HTML("Deadline date"),
          minWidth = 100,
          align = "left",
          style = function(value, index) {
            Reception_date = d[index, "Reception_date"]
            if (is.na(Reception_date)) {
              if (is.na(value)) {
                list(background = "#FFFFFF")
              } else if (value-today() < 0) {
                list(background = "#FF0025")
              } else if (value-today() <= 7) {
                list(background = "orange")
              } else if (value-today() <= 30) {
                list(background = "yellow")
              } else {
                list(background = "white")
              }
            } else {
              list(background = "white")
            }
          },
          class = "border-right"
        ),
        Reception_date= colDef(
          name = htmltools::HTML("Reception date"),
          minWidth = 100,
          align = "left",
          style = function(value, index) {
            Deadline_date = d[index, "Deadline_date"]
            if (is.na(value)) {
              list(background = "#FFFFFF")
            } else if (value <= Deadline_date) {
              list(background = "lightgreen")
            } else {
              list(background = "#FF0000")
            }
          },
          class = "border-right"
        ),
        Project_ID = colDef(
          name = htmltools::HTML("Project ID"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        ),
        Request_type = colDef(
          name = htmltools::HTML("Request type"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        ),
        Document_type = colDef(
          name = htmltools::HTML("Document type"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        ),
        Recivieng_request_date = colDef(
          name = htmltools::HTML("Recivieng request date"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        )
        
      )
    )
  })
  output$download3 <- downloadHandler(
    filename = function() {
      paste("Pending documents (The Calender set on Gregorian)-", Sys.Date(), ".csv", sep="")
    },
    content = function(file) {
      write.csv(d3() , file, row.names = FALSE)
    }
  )
  
  d33=reactive({
    req(data_Pending_1())
    d <- data_Pending_1() %>% 
      mutate(Recivieng_request_date_sh=f(Recivieng_request_date),
             Deadline_date_sh=f(Deadline_date),
             Reception_date_sh=f(Reception_date))
    return(d)
  })
  output$Table_33 <- renderReactable({
    req(d33())
    d=d33()
    
    reactable(
      d,
      pagination = TRUE,
      defaultPageSize = 15,
      fullWidth=TRUE,
      style = list(
        fontSize = 12,
        fontFamily = "Arial",
        border = "1px solid #ddd"
      )
      ,
      theme = reactableTheme(
        headerStyle = list(
          "&:hover[aria-sort]" = list(background = "hsl(0, 0%, 96%)"),
          "&[aria-sort='ascending'], &[aria-sort='descending']" = list(background = "hsl(0, 0%, 96%)"),
          borderColor = "blue"
        )
      ),
      columns = list(
        Deadline_date_sh = colDef(
          name = htmltools::HTML("Deadline date"),
          minWidth = 100,
          align = "left",
          style = function(value, index) {
            Reception_date = d[index, "Reception_date"]
            Deadline_date = d[index, "Deadline_date"]
            if (is.na(Reception_date)) {
              if (is.na(Deadline_date)) {
                list(background = "#FFFFFF")
              } else if (Deadline_date-today() < 0) {
                list(background = "#FF0025")
              } else if (Deadline_date-today() <= 7) {
                list(background = "orange")
              } else if (Deadline_date-today() <= 30) {
                list(background = "yellow")
              } else {
                list(background = "white")
              }
            } else {
              list(background = "white")
            }
          },
          class = "border-right"
        ),
        Reception_date_sh= colDef(
          name = htmltools::HTML("Reception date"),
          minWidth = 100,
          align = "left",
          style = function(value, index) {
            Deadline_date = d[index, "Deadline_date"]
            Reception_date = d[index, "Reception_date"]
            if (is.na(Reception_date)) {
              list(background = "#FFFFFF")
            } else if (Reception_date <= Deadline_date) {
              list(background = "lightgreen")
            } else {
              list(background = "#FF0000")
            }
          },
          class = "border-right"
        ),
        Project_ID = colDef(
          name = htmltools::HTML("Project ID"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        ),
        Request_type = colDef(
          name = htmltools::HTML("Request type"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        ),
        Document_type = colDef(
          name = htmltools::HTML("Document type"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        ),
        Recivieng_request_date_sh = colDef(
          name = htmltools::HTML("Recivieng request date"),
          minWidth = 100,
          align = "left",
          class = "border-right"
        ),
        Recivieng_request_date = colDef(
          show = FALSE
        ),
        Deadline_date = colDef(
          show = FALSE
        ),
        Reception_date = colDef(
          show = FALSE
        )
        
      )
    )
  })
  output$download33 <- downloadHandler(
    filename = function() {
      paste("Pending documents (The Calender set on Hijri Shamsi)-", Sys.Date(), ".csv", sep="")
    },
    content = function(file) {
      write.csv(d3() , file, row.names = FALSE)
    }
  )
  
  
}

shinyApp(ui = ui, server = server)
