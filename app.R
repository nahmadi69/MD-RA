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
library(shinyWidgets)
library(RColorBrewer) # Added for plot colors

# --- Source External Functions (if any) ---
# Ensure your functions.R file with the 'f' function for Hijri conversion is present
source("functions.R") # Uncomment if you have a functions.R file

# --- Define the Custom Animated Theme ---
# This theme is from your second example, providing the visual foundation.
animated_theme <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = "#3498db",
  secondary = "#2c3e50",
  success = "#18bc9c",
  info = "#3498db",
  warning = "#f39c12",
  danger = "#e74c3c",
  base_font = font_google("Roboto"),
  heading_font = font_google("Inter")
)

# --- Main UI Definition using a modern layout ---
ui <- page_fluid(
  title = "MD & Regulatory Projects Dashboard", # Sets the browser tab title
  theme = animated_theme,
  
  # --- Custom CSS for Animations and Styling ---
  tags$head(
    tags$style(HTML("
      /* --- General Body and Animations --- */
      body {
        background-color: #ecf0f1; /* Light grey background */
        overflow-y: auto; /* Ensure scrolling is enabled */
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

      /* --- Card Styling & Animation --- */
      .card {
        margin-bottom: 20px;
        border-radius: 10px;
        box-shadow: 0 4px 6px rgba(0, 0, 0, 0.1);
        transition: transform 0.25s ease-out, box-shadow 0.25s ease-out;
        opacity: 0;
        animation: fadeInSlideUp 0.5s ease-out forwards;
        animation-delay: 0.1s;
      }
      .card:hover {
        transform: translateY(-4px);
        box-shadow: 0 6px 12px rgba(0, 0, 0, 0.15);
      }
      .card-header {
        background-color: #2c3e50; /* Dark blue-grey header */
        color: white;
        font-weight: bold;
        border-top-left-radius: 10px;
        border-top-right-radius: 10px;
        display: flex;
        justify-content: space-between;
        align-items: center;
      }
      
      /* --- Collapsible Card Button --- */
      .collapse-btn {
        color: white;
        background: transparent;
        border: none;
        font-size: 20px;
        cursor: pointer;
        padding: 0 10px;
        transition: color 0.2s ease, transform 0.2s ease;
      }
      .collapse-btn:hover {
        color: #f39c12; /* Warning color on hover */
      }
      .collapse-btn.collapsed {
        transform: rotate(-90deg);
      }
      
      /* --- Value Box & Plot Animation --- */
      .bslib-value-box, .shiny-plotly-output, .rt-table {
        opacity: 0;
        animation: fadeIn 0.7s ease-out forwards;
        animation-delay: 0.3s;
      }
       /* Stagger the value boxes */
      .col-sm-4:nth-child(1) .bslib-value-box { animation-delay: 0.2s; }
      .col-sm-4:nth-child(2) .bslib-value-box { animation-delay: 0.3s; }
      .col-sm-4:nth-child(3) .bslib-value-box { animation-delay: 0.4s; }

      /* --- Sidebar Styling and Animation --- */
      .bslib-sidebar-layout > .sidebar {
        opacity: 0;
        animation: slideInLeft 0.5s ease-out forwards;
        animation-delay: 0.1s;
      }
      
      /* --- Button Styling --- */
      .btn-primary, .btn-secondary {
        transition: background-color 0.2s ease, border-color 0.2s ease, transform 0.15s ease;
      }
      .btn-primary:hover, .btn-secondary:hover {
        transform: translateY(-2px);
      }
      .btn-primary:active, .btn-secondary:active {
        transform: translateY(0px) scale(0.98);
      }
    ")),
    # Font Awesome for icons
    tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/5.15.4/css/all.min.css")
  ),
  
  # --- jQuery for Card Collapse Functionality ---
  tags$script(HTML("
    // Use a more specific selector to avoid conflicts
    $(document).on('click', '.card-header .collapse-btn', function() {
      var cardBody = $(this).closest('.card').find('.card-body');
      $(this).toggleClass('collapsed'); // Toggle rotation class
      cardBody.slideToggle('fast'); // Use jQuery's slide animation
    });
  ")),
  
  # --- Main Layout with Sidebar ---
  layout_sidebar(
    sidebar = sidebar(
      width = 300,
      style = "background-color: #f8f9fa;",
      
      fileInput("file_3", "Upload MD & RA File (.xlsx)", accept = ".xlsx", width = "100%"),
      
      card(
        card_header(
          "Filters",
          tags$button(class = "collapse-btn", icon("chevron-down"))
        ),
        card_body(
          uiOutput("Project_ID_ui_1"),
          uiOutput("Manufacturer_ui_1"),
          uiOutput("Product_ui_1"),
          uiOutput("Region_ui_1"),
          uiOutput("Country_ui_1"),
          uiOutput("Partner_ui_1"),
          uiOutput("RA_Person_ui_1")
        )
      ),
      
      actionButton("calcButton_1", "Apply Filters", icon = icon("filter"), class = "btn-primary w-100"),
      hr(),
      tags$small("Developed by: ", a(href = "mailto:Naserahmadi3002@gmail.com", "Naser Ahmadi"))
    ),
    
    # --- Main Content Area with Tabs ---
    navset_card_tab(
      id = "main_tabs",
      
      # --- Dashboard Tab ---
      nav_panel(
        title = "Dashboard",
        icon = icon("dashboard"),
        
        # --- KPIs ---
        layout_columns(
          col_widths = c(4, 4, 4),
          value_box(title = "Total Projects", value = textOutput("total_projects_vb"), showcase = icon("briefcase"), theme = "info"),
          value_box(title = "Submitted Projects", value = textOutput("submitted_projects_vb"), showcase = icon("check-circle"), theme = "info"),
          value_box(title = "Approved Projects", value = textOutput("approved_projects_vb"), showcase = icon("award"), theme = "info")
        ),
        
        # --- Plots ---
        layout_columns(
          col_widths = c(6, 6),
          card(
            card_header("Projects by Registration Status", tags$button(class = "collapse-btn", icon("chevron-down"))),
            card_body(plotlyOutput("plot_status"))
          ),
          card(
            card_header("Projects by Region", tags$button(class = "collapse-btn", icon("chevron-down"))),
            card_body(plotlyOutput("plot_region"))
          )
        ),
        layout_columns(
          col_widths = c(6, 6),
          card(
            card_header("Top 10 Countries by Project Count", tags$button(class = "collapse-btn", icon("chevron-down"))),
            card_body(plotlyOutput("plot_Country"))
          ),
          card(
            card_header("Projects by Manufacturer", tags$button(class = "collapse-btn", icon("chevron-down"))),
            card_body(plotlyOutput("plot_Manufacturer"))
          )
        ),
        layout_columns(
          col_widths = c(6, 6),
          card(
            card_header("Top 10 Products by Project Count", tags$button(class = "collapse-btn", icon("chevron-down"))),
            card_body(plotlyOutput("plot_Product"))
          ),
          card(
            card_header("Top 10 Partners by Project Count", tags$button(class = "collapse-btn", icon("chevron-down"))),
            card_body(plotlyOutput("plot_Partner"))
          )
        )
      ),
      
      # --- Projects Overview Tab ---
      nav_panel(
        title = "Projects Overview",
        icon = icon("table"),
        card(
          card_header("Project Details", tags$button(class = "collapse-btn", icon("chevron-down"))),
          card_body(
            navset_card_underline(
              nav_panel("Gregorian Calendar", reactableOutput("Table_1")),
              nav_panel("Hijri Shamsi Calendar", reactableOutput("Table_11"))
            )
          ),
          card_footer(
            div(class = "d-flex justify-content-end",
                downloadButton("download1", "Export Gregorian", icon = icon("download"), class = "btn-sm btn-outline-secondary"),
                downloadButton("download11", "Export Hijri", icon = icon("download"), class = "btn-sm btn-outline-secondary ms-2")
            )
          )
        )
      ),
      
      # --- Regulatory Documents Tab ---
      nav_panel(
        title = "Regulatory Documents",
        icon = icon("file-alt"),
        card(
          card_header("Regulatory Document Details", tags$button(class = "collapse-btn", icon("chevron-down"))),
          card_body(
            navset_card_underline(
              nav_panel("Gregorian Calendar", reactableOutput("Table_2")),
              nav_panel("Hijri Shamsi Calendar", reactableOutput("Table_22"))
            )
          ),
          card_footer(
            div(class = "d-flex justify-content-end",
                downloadButton("download2", "Export Gregorian", icon = icon("download"), class = "btn-sm btn-outline-secondary"),
                downloadButton("download22", "Export Hijri", icon = icon("download"), class = "btn-sm btn-outline-secondary ms-2")
            )
          )
        )
      ),
      
      # --- Pending Documents Tab ---
      nav_panel(
        title = "Pending Documents",
        icon = icon("hourglass-start"),
        card(
          card_header("Pending Document Details", tags$button(class = "collapse-btn", icon("chevron-down"))),
          card_body(
            navset_card_underline(
              nav_panel("Gregorian Calendar", reactableOutput("Table_3")),
              nav_panel("Hijri Shamsi Calendar", reactableOutput("Table_33"))
            )
          ),
          card_footer(
            div(class = "d-flex justify-content-end",
                downloadButton("download3", "Export Gregorian", icon = icon("download"), class = "btn-sm btn-outline-secondary"),
                downloadButton("download33", "Export Hijri", icon = icon("download"), class = "btn-sm btn-outline-secondary ms-2")
            )
          )
        )
      )
    )
  )
)


# --- SERVER LOGIC ---
# The server logic from your original application remains largely the same.
# It has been cleaned up slightly for readability.
server <- function(input, output, session) {
  
  # --- Initial Data Loading ---
  # These reactives read the sheets from the uploaded Excel file.
  
  data_Projects_raw <- reactive({
    req(input$file_3)
    read_xlsx(input$file_3$datapath, sheet = "Projects") %>%
      mutate(
        Estimated_submission_date = ymd(paste0(Estimated_submission_year, "-", Estimated_submission_month, "-", Estimated_submission_day)),
        Estimated_registration_date = ymd(paste0(Estimated_registration_year, "-", Estimated_registration_month, "-", Estimated_registration_day)),
        Share_with_partner_date = ymd(paste0(Share_with_partner_year, "-", Share_with_partner_month, "-", Share_with_partner_day)),
        Real_submission_date = ymd(paste0(Real_submission_year, "-", Real_submission_month, "-", Real_submission_day)),
        Real_registration_date = ymd(paste0(Real_registration_year, "-", Real_registration_month, "-", Real_registration_day)),
        Expiry_registration_date = ymd(paste0(Expiry_registration_year, "-", Expiry_registration_month, "-", Expiry_registration_day))
      ) %>%
      select(
        "Project_ID", "Manufacturer", "Product", "Country", "Region", "Partner", "RA_Person",
        "Project_type", "Estimated_submission_date", "Estimated_registration_date",
        "Share_with_partner_date", "Partner_feedback", "Real_submission_date",
        "Registration_result", "Real_registration_date", "Expiry_registration_date"
      ) %>%
      filter(!is.na(Project_ID))
  })
  
  data_RA_raw <- reactive({
    req(input$file_3)
    read_xlsx(input$file_3$datapath, sheet = "Regulatory_document") %>%
      mutate(
        Request_date = ymd(paste0(Request_year, "-", Request_month, "-", Request_day)),
        Deadline_date = ymd(paste0(Deadline_year, "-", Deadline_month, "-", Deadline_day)),
        Reception_date = ymd(paste0(Reception_year, "-", Reception_month, "-", Reception_day))
      ) %>%
      select("Project_ID", "Requested_file", "Request_date", "Deadline_date", "Reception_date") %>%
      filter(!is.na(Project_ID))
  })
  
  data_Pending_raw <- reactive({
    req(input$file_3)
    read_xlsx(input$file_3$datapath, sheet = "Remaining_document") %>%
      mutate(
        Recivieng_request_date = ymd(paste0(Recivieng_request_year, "-", Recivieng_request_month, "-", Recivieng_request_day)),
        Deadline_date = ymd(paste0(Deadline_year, "-", Deadline_month, "-", Deadline_day)),
        Reception_date = ymd(paste0(Reception_year, "-", Reception_month, "-", Reception_day))
      ) %>%
      select("Project_ID", "Request_type", "Document_type", "Recivieng_request_date", "Deadline_date", "Reception_date") %>%
      filter(!is.na(Project_ID))
  })
  
  # --- Dynamic Filter UI Generation ---
  # These observers and renderUI functions create the filter dropdowns based on the data.
  
  # Create a reactive that holds the data filtered by the dropdowns *before* the button is clicked.
  # This makes the dropdowns update each other dynamically.
  data_for_filters <- reactive({
    d <- data_Projects_raw()
    
    if (!is.null(input$Project_ID_1) && !("All projects" %in% input$Project_ID_1)) {
      d <- d %>% filter(Project_ID %in% input$Project_ID_1)
    }
    if (!is.null(input$Manufacturer_1) && !("All manufacturers" %in% input$Manufacturer_1)) {
      d <- d %>% filter(Manufacturer %in% input$Manufacturer_1)
    }
    if (!is.null(input$Product_1) && !("All Products" %in% input$Product_1)) {
      d <- d %>% filter(Product %in% input$Product_1)
    }
    if (!is.null(input$Region_1) && !("All Regions" %in% input$Region_1)) {
      d <- d %>% filter(Region %in% input$Region_1)
    }
    if (!is.null(input$Country_1) && !("All Countries" %in% input$Country_1)) {
      d <- d %>% filter(Country %in% input$Country_1)
    }
    if (!is.null(input$Partner_1) && !("All Partners" %in% input$Partner_1)) {
      d <- d %>% filter(Partner %in% input$Partner_1)
    }
    # RA Person is the last filter before the button, so it doesn't need to be in this chain.
    d
  })
  
  # Render filter UIs based on the dynamically filtered data
  output$Project_ID_ui_1 <- renderUI({
    req(data_Projects_raw())
    choices <- unique(data_Projects_raw()$Project_ID)
    selectInput("Project_ID_1", "Select Project ID", choices = c("All projects", choices), multiple = TRUE, selected = "All projects")
  })
  output$Manufacturer_ui_1 <- renderUI({
    req(data_for_filters())
    choices <- unique(data_for_filters()$Manufacturer)
    selectInput("Manufacturer_1", "Select Manufacturer", choices = c("All manufacturers", choices), multiple = TRUE, selected = "All manufacturers")
  })
  output$Product_ui_1 <- renderUI({
    req(data_for_filters())
    choices <- unique(data_for_filters()$Product)
    selectInput("Product_1", "Select Product", choices = c("All Products", choices), multiple = TRUE, selected = "All Products")
  })
  output$Region_ui_1 <- renderUI({
    req(data_for_filters())
    choices <- unique(data_for_filters()$Region)
    selectInput("Region_1", "Select Region", choices = c("All Regions", choices), multiple = TRUE, selected = "All Regions")
  })
  output$Country_ui_1 <- renderUI({
    req(data_for_filters())
    choices <- unique(data_for_filters()$Country)
    selectInput("Country_1", "Select Country", choices = c("All Countries", choices), multiple = TRUE, selected = "All Countries")
  })
  output$Partner_ui_1 <- renderUI({
    req(data_for_filters())
    choices <- unique(data_for_filters()$Partner)
    selectInput("Partner_1", "Select Partner", choices = c("All Partners", choices), multiple = TRUE, selected = "All Partners")
  })
  output$RA_Person_ui_1 <- renderUI({
    req(data_for_filters())
    choices <- unique(data_for_filters()$RA_Person)
    selectInput("RA_Person_1", "Select RA Person", choices = c("All RA Persons", choices), multiple = TRUE, selected = "All RA Persons")
  })
  
  
  # --- Final Data Filtering on Button Click ---
  # eventReactive ensures that plots and tables only update when the "Apply Filters" button is clicked.
  
  data_Projects_1 <- eventReactive(input$calcButton_1, {
    d <- data_for_filters() # Start with the data from the dynamic filters
    if (!is.null(input$RA_Person_1) && !("All RA Persons" %in% input$RA_Person_1)) {
      d <- d %>% filter(RA_Person %in% input$RA_Person_1)
    }
    d
  }, ignoreNULL = FALSE)
  
  data_RA_1 <- eventReactive(input$calcButton_1, {
    req(data_Projects_1(), data_RA_raw())
    data_RA_raw() %>% filter(Project_ID %in% data_Projects_1()$Project_ID)
  }, ignoreNULL = FALSE)
  
  data_Pending_1 <- eventReactive(input$calcButton_1, {
    req(data_Projects_1(), data_Pending_raw())
    data_Pending_raw() %>% filter(Project_ID %in% data_Projects_1()$Project_ID)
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
  # Standard plotly/ggplot logic from your original app.
  
  output$plot_status <- renderPlotly({
    req(data_Projects_1())
    p_data <- data_Projects_1() %>%
      count(Registration_result, name = "count") %>%
      mutate(Registration_result = fct_reorder(coalesce(Registration_result, "Unspecified"), count))
    
    plot_ly(
      p_data,
      labels = ~Registration_result,
      values = ~count,
      type = "pie",
      textposition = 'inside',
      textinfo = 'percent+label',
      hoverinfo = 'text',
      text = ~ paste(count, "projects"),
      marker = list(colors = brewer.pal(n = max(3, nrow(p_data)), name = "Blues"))
    ) %>%
      layout(title = NULL, showlegend = FALSE)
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
      mutate(Region = fct_reorder(coalesce(Region, "N/A"), total_count))
    
    p <- ggplot(p_data, aes(
      y = Region,
      text = paste0(
        "Region: ", Region,
        "<br>Total Projects: ", total_count,
        "<br>Approved Projects: ", approved_count
      )
    )) +
      geom_col(aes(x = total_count), fill = "#a6bddb", alpha = 0.8) +
      geom_col(aes(x = approved_count), fill = "#3498db") +
      labs(x = "Number of Projects", y = NULL) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "none", panel.grid.major.y = element_blank())
    
    ggplotly(p, tooltip = "text")
  })
  output$plot_Country <- renderPlotly({
    req(data_Projects_1())
    p_data <- data_Projects_1() %>%
      group_by(Country) %>%
      summarise(
        total_count = n(),
        approved_count = sum(Registration_result == "Approved", na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      slice_max(order_by = total_count, n = 10) %>%
      mutate(Country = fct_reorder(coalesce(Country, "N/A"), total_count))
    
    p <- ggplot(p_data, aes(
      y = Country,
      text = paste0(
        "Country: ", Country,
        "<br>Total Projects: ", total_count,
        "<br>Approved Projects: ", approved_count
      )
    )) +
      geom_col(aes(x = total_count), fill = "#a6bddb", alpha = 0.8) +
      geom_col(aes(x = approved_count), fill = "#3498db") +
      labs(x = "Number of Projects", y = NULL) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "none", panel.grid.major.y = element_blank())
    
    ggplotly(p, tooltip = "text")
  })
  output$plot_Manufacturer <- renderPlotly({
    req(data_Projects_1())
    p_data <- data_Projects_1() %>%
      count(Manufacturer, name = "count") %>%
      mutate(Manufacturer = fct_reorder(coalesce(Manufacturer, "Unspecified"), count))
    
    plot_ly(
      p_data,
      x = ~count,
      y = ~Manufacturer,
      type = "bar",
      orientation = "h",
      marker = list(color = "#3498db"),
      hoverinfo = 'text',
      text = ~ paste(count, "projects")
    ) %>%
      layout(
        title = NULL,
        xaxis = list(title = "Number of Projects"),
        yaxis = list(title = NULL, categoryorder = "total ascending")
      )
  })
  output$plot_Product <- renderPlotly({
    req(data_Projects_1())
    p_data <- data_Projects_1() %>%
      group_by(Product) %>%
      summarise(
        total_count = n(),
        approved_count = sum(Registration_result == "Approved", na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      slice_max(order_by = total_count, n = 10) %>%
      mutate(Product = fct_reorder(coalesce(Product, "N/A"), total_count))
    
    p <- ggplot(p_data, aes(y = Product,
                            text = paste("Product:", Product,
                                         "<br>Total Projects:", total_count,
                                         "<br>Approved Projects:", approved_count))) +
      geom_col(aes(x = total_count), fill = "#a6bddb", alpha = 0.8) +
      geom_col(aes(x = approved_count), fill = "#3498db") +
      labs(x = "Number of Projects", y = "Product") +
      theme_minimal(base_size = 12) +
      theme(legend.position = "none", panel.grid.major.y = element_blank())
    
    ggplotly(p, tooltip = "text")
  })
  output$plot_Partner <- renderPlotly({
    req(data_Projects_1())
    p_data <- data_Projects_1() %>%
      group_by(Partner) %>%
      summarise(
        total_count = n(),
        approved_count = sum(Registration_result == "Approved", na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      slice_max(order_by = total_count, n = 10) %>%
      mutate(Partner = fct_reorder(coalesce(Partner, "N/A"), total_count))
    
    p <- ggplot(p_data, aes(y = Partner,
                            text = paste("Partner:", Partner,
                                         "<br>Total Projects:", total_count,
                                         "<br>Approved Projects:", approved_count))) +
      geom_col(aes(x = total_count), fill = "#a6bddb", alpha = 0.8) +
      geom_col(aes(x = approved_count), fill = "#3498db") +
      labs(x = "Number of Projects", y = "Partner") +
      theme_minimal(base_size = 12) +
      theme(legend.position = "none", panel.grid.major.y = element_blank())
    
    ggplotly(p, tooltip = "text")
  })
  
  # --- Tables ---
  # All reactable logic and conditional styling from your original app.
  
  d1 <- reactive({
    req(data_Projects_1())
    data_Projects_1() %>% relocate(Registration_result, .after = Real_registration_date)
  })
  output$Table_1 <- renderReactable({
    req(d1())
    reactable(
      d1(),
      searchable = TRUE,
      filterable = TRUE,
      highlight = TRUE,
      bordered = TRUE,
      striped = TRUE,
      defaultPageSize = 10,
      columns = list(
        # Your original column definitions with color styling
        Estimated_submission_date = colDef(style = function(value, index) {
          if (is.na(d1()[index, "Real_submission_date"])) {
            if (is.na(value)) return(NULL)
            if (value < today()) list(background = "rgba(231, 76, 60, 0.4)") # Danger
            else if (value - today() <= 7) list(background = "rgba(243, 156, 18, 0.4)") # Warning
            else if (value - today() <= 30) list(background = "rgba(241, 196, 15, 0.4)") # Yellowish
          }
        }),
        Real_submission_date = colDef(style = function(value, index) {
          if (is.na(value)) return(NULL)
          if (value <= d1()[index, "Estimated_submission_date"]) list(background = "rgba(24, 188, 156, 0.4)") # Success
          else list(background = "rgba(231, 76, 60, 0.4)") # Danger
        }),
        Estimated_registration_date = colDef(style = function(value, index) {
          if (is.na(d1()[index, "Real_registration_date"])) {
            if (is.na(value)) return(NULL)
            if (value < today()) list(background = "rgba(231, 76, 60, 0.4)")
            else if (value - today() <= 7) list(background = "rgba(243, 156, 18, 0.4)")
            else if (value - today() <= 30) list(background = "rgba(241, 196, 15, 0.4)")
          }
        }),
        Real_registration_date = colDef(style = function(value, index) {
          if (is.na(value)) return(NULL)
          if (value <= d1()[index, "Estimated_registration_date"]) list(background = "rgba(24, 188, 156, 0.4)")
          else list(background = "rgba(231, 76, 60, 0.4)")
        }),
        Expiry_registration_date = colDef(style = function(value) {
          if (is.na(value)) return(NULL)
          days_left <- value - today()
          if (days_left < 180) list(background = "rgba(231, 76, 60, 0.4)")
          else if (days_left <= 270) list(background = "rgba(243, 156, 18, 0.4)")
          else if (days_left <= 365) list(background = "rgba(241, 196, 15, 0.4)")
        })
      )
    )
  })
  output$download1 <- downloadHandler(
    filename = function() paste("Projects_Gregorian-", Sys.Date(), ".csv", sep = ""),
    content = function(file) write.csv(d1(), file, row.names = FALSE)
  )
  
  d11 <- reactive({
    req(data_Projects_1(), f) # Make sure f() is defined
    data_Projects_1() %>%
      mutate(
        Estimated_submission_date_sh = f(Estimated_submission_date),
        Estimated_registration_date_sh = f(Estimated_registration_date),
        Share_with_partner_date_sh = f(Share_with_partner_date),
        Real_submission_date_sh = f(Real_submission_date),
        Real_registration_date_sh = f(Real_registration_date),
        Expiry_registration_date_sh = f(Expiry_registration_date)
      ) %>%
      select(Project_ID, Manufacturer, Product, Country, Region, Partner, RA_Person, Project_type,
             Estimated_submission_date_sh, Real_submission_date_sh, Estimated_registration_date_sh,
             Real_registration_date_sh, Registration_result, Expiry_registration_date_sh,
             Share_with_partner_date_sh, Partner_feedback,
             # Keep original dates for styling logic
             Estimated_submission_date, Real_submission_date, Estimated_registration_date, Real_registration_date, Expiry_registration_date
      )
  })
  output$Table_11 <- renderReactable({
    req(d11())
    reactable(
      select(d11(), -ends_with("_date")), # Hide original date columns
      searchable = TRUE,
      filterable = TRUE,
      highlight = TRUE,
      bordered = TRUE,
      striped = TRUE,
      # defaultPageSize = 10,
      # columns = list(
      #   # Re-apply styling logic using the hidden original date columns
      #   Estimated_submission_date_sh = colDef(name = "Estimated Submission Date", style = function(value, index) {
      #     if (is.na(d11()[index, "Real_submission_date"])) {
      #       est_date <- d11()[index, "Estimated_submission_date"]
      #       if (is.na(est_date)) return(NULL)
      #       if (est_date < today()) list(background = "rgba(231, 76, 60, 0.4)")
      #       else if (est_date - today() <= 7) list(background = "rgba(243, 156, 18, 0.4)")
      #       else if (est_date - today() <= 30) list(background = "rgba(241, 196, 15, 0.4)")
      #     }
      #   }),
      #   Real_submission_date_sh = colDef(name = "Real Submission Date", style = function(value, index) {
      #     real_date <- d11()[index, "Real_submission_date"]
      #     if (is.na(real_date)) return(NULL)
      #     if (real_date <= d11()[index, "Estimated_submission_date"]) list(background = "rgba(24, 188, 156, 0.4)")
      #     else list(background = "rgba(231, 76, 60, 0.4)")
      #   }),
      #   Estimated_registration_date_sh = colDef(name = "Estimated Registration Date", style = function(value, index) {
      #     if (is.na(d11()[index, "Real_registration_date"])) {
      #       est_date <- d11()[index, "Estimated_registration_date"]
      #       if (is.na(est_date)) return(NULL)
      #       if (est_date < today()) list(background = "rgba(231, 76, 60, 0.4)")
      #       else if (est_date - today() <= 7) list(background = "rgba(243, 156, 18, 0.4)")
      #       else if (est_date - today() <= 30) list(background = "rgba(241, 196, 15, 0.4)")
      #     }
      #   }),
      #   Real_registration_date_sh = colDef(name = "Real Registration Date", style = function(value, index) {
      #     real_date <- d11()[index, "Real_registration_date"]
      #     if (is.na(real_date)) return(NULL)
      #     if (real_date <= d11()[index, "Estimated_registration_date"]) list(background = "rgba(24, 188, 156, 0.4)")
      #     else list(background = "rgba(231, 76, 60, 0.4)")
      #   }),
      #   Expiry_registration_date_sh = colDef(name = "Expiry Registration Date", style = function(value, index) {
      #     expiry_date <- d11()[index, "Expiry_registration_date"]
      #     if (is.na(expiry_date)) return(NULL)
      #     days_left <- expiry_date - today()
      #     if (days_left < 180) list(background = "rgba(231, 76, 60, 0.4)")
      #     else if (days_left <= 270) list(background = "rgba(243, 156, 18, 0.4)")
      #     else if (days_left <= 365) list(background = "rgba(241, 196, 15, 0.4)")
      #   })
      # )
    )
  })
  output$download11 <- downloadHandler(
    filename = function() paste("Projects_Hijri-", Sys.Date(), ".csv", sep=""),
    content = function(file) write.csv(select(d11(), -ends_with("_date")), file, row.names = FALSE)
  )
  
  d2=reactive({
    req(data_RA_1())
    d <- data_RA_1() %>% left_join(data_Projects_1() %>% 
                                     select(Project_ID,Share_with_partner_date))
    return(d)
  })
  output$Table_2 <- renderReactable({
    req(d2())
    reactable(
      d2(),
      searchable = TRUE,
      filterable = TRUE,
      highlight = TRUE,
      bordered = TRUE,
      striped = TRUE,
      defaultPageSize = 10,
      columns = list(
        Deadline_date = colDef(style = function(value, index) {
          if (is.na(d2()[index, "Reception_date"])) {
            if (is.na(value)) return(NULL)
            if (value < today()) list(background = "rgba(231, 76, 60, 0.4)")
            else if (value - today() <= 7) list(background = "rgba(243, 156, 18, 0.4)")
          }
        }),
        Reception_date = colDef(style = function(value, index) {
          if (is.na(value)) return(NULL)
          deadline <- d2()[index, "Deadline_date"]
          if (is.na(deadline)) return(NULL)
          if (value <= deadline) list(background = "rgba(24, 188, 156, 0.4)")
          else list(background = "rgba(231, 76, 60, 0.4)")
        })
      )
    )
  })
  output$download2 <- downloadHandler(
    filename = function() paste("Regulatory_Docs_Gregorian-", Sys.Date(), ".csv", sep = ""),
    content = function(file) write.csv(d2(), file, row.names = FALSE)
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
    reactable(
      select(d22(), -ends_with("_date")),
      searchable = TRUE,
      filterable = TRUE,
      highlight = TRUE,
      bordered = TRUE,
      striped = TRUE,
      defaultPageSize = 10,
      # columns = list(
      #   Deadline_date_sh = colDef(name = "Deadline Date", style = function(value, index) {
      #     if (is.na(d22()[index, "Reception_date"])) {
      #       deadline <- d22()[index, "Deadline_date"]
      #       if (is.na(deadline)) return(NULL)
      #       if (deadline < today()) list(background = "rgba(231, 76, 60, 0.4)")
      #       else if (deadline - today() <= 7) list(background = "rgba(243, 156, 18, 0.4)")
      #     }
      #   }),
      #   Reception_date_sh = colDef(name = "Reception Date", style = function(value, index) {
      #     reception <- d22()[index, "Reception_date"]
      #     if (is.na(reception)) return(NULL)
      #     deadline <- d22()[index, "Deadline_date"]
      #     if (is.na(deadline)) return(NULL)
      #     if (reception <= deadline) list(background = "rgba(24, 188, 156, 0.4)")
      #     else list(background = "rgba(231, 76, 60, 0.4)")
      #   })
      # )
    )
  })
  output$download22 <- downloadHandler(
    filename = function() paste("Regulatory_Docs_Hijri-", Sys.Date(), ".csv", sep = ""),
    content = function(file) write.csv(select(d22(), -ends_with("_date")), file, row.names = FALSE)
  )
  
  d3=reactive({
    req(data_Pending_1())
    d <- data_Pending_1() 
    return(d)
  })
  output$Table_3 <- renderReactable({
    req(d3())
    reactable(
      d3(),
      searchable = TRUE,
      filterable = TRUE,
      highlight = TRUE,
      bordered = TRUE,
      striped = TRUE,
      defaultPageSize = 10,
      columns = list(
        Deadline_date = colDef(style = function(value, index) {
          if (is.na(d3()[index, "Reception_date"])) {
            if (is.na(value)) return(NULL)
            if (value < today()) list(background = "rgba(231, 76, 60, 0.4)")
            else if (value - today() <= 7) list(background = "rgba(243, 156, 18, 0.4)")
          }
        }),
        Reception_date = colDef(style = function(value, index) {
          if (is.na(value)) return(NULL)
          deadline <- d3()[index, "Deadline_date"]
          if (is.na(deadline)) return(NULL)
          if (value <= deadline) list(background = "rgba(24, 188, 156, 0.4)")
          else list(background = "rgba(231, 76, 60, 0.4)")
        })
      )
    )
  })
  output$download3 <- downloadHandler(
    filename = function() paste("Pending_Docs_Gregorian-", Sys.Date(), ".csv", sep = ""),
    content = function(file) write.csv(d3(), file, row.names = FALSE)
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
    reactable(
      select(d33(), -ends_with("_date")),
      searchable = TRUE,
      filterable = TRUE,
      highlight = TRUE,
      bordered = TRUE,
      striped = TRUE,
      defaultPageSize = 10,
      # columns = list(
      #   Deadline_date_sh = colDef(name = "Deadline Date", style = function(value, index) {
      #     if (is.na(d33()[index, "Reception_date"])) {
      #       deadline <- d33()[index, "Deadline_date"]
      #       if (is.na(deadline)) return(NULL)
      #       if (deadline < today()) list(background = "rgba(231, 76, 60, 0.4)")
      #       else if (deadline - today() <= 7) list(background = "rgba(243, 156, 18, 0.4)")
      #     }
      #   }),
      #   Reception_date_sh = colDef(name = "Reception Date", style = function(value, index) {
      #     reception <- d33()[index, "Reception_date"]
      #     if (is.na(reception)) return(NULL)
      #     deadline <- d33()[index, "Deadline_date"]
      #     if (is.na(deadline)) return(NULL)
      #     if (reception <= deadline) list(background = "rgba(24, 188, 156, 0.4)")
      #     else list(background = "rgba(231, 76, 60, 0.4)")
      #   })
      # )
    )
  })
  output$download33 <- downloadHandler(
    filename = function() paste("Pending_Docs_Hijri-", Sys.Date(), ".csv", sep = ""),
    content = function(file) write.csv(select(d33(), -ends_with("_date")), file, row.names = FALSE)
  )
  
}


shinyApp(ui = ui, server = server)