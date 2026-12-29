# --- Load Required Libraries ---
library(shiny)
library(bslib)
library(readxl)
library(dplyr)
library(ggplot2)
library(plotly)
library(tidyverse)
library(reactable)
library(lubridate)
library(shinyWidgets)
library(RColorBrewer)

# --- Professional Theme ---
animated_theme <- bs_theme(
  version = 5,
  bg = "#F5F7FB",
  fg = "#111827",
  primary = "#1D4ED8",
  secondary = "#475569",
  success = "#059669",
  info = "#2563EB",
  warning = "#D97706",
  danger = "#DC2626",
  base_font = font_google("Inter"),
  heading_font = font_google("Inter"),
  code_font = font_google("JetBrains Mono"),
  border_radius = "0.9rem",
  btn_border_radius = "0.7rem",
  card_border_radius = "1rem",
  card_border_color = "#E5E7EB",
  card_bg = "#FFFFFF",
  input_border_radius = "0.7rem"
)

# --- UI ---
ui <- page_fluid(
  title = "MD & Regulatory Projects Dashboard",
  theme = animated_theme,
  
  tags$head(
    tags$style(HTML("
      :root {
        --bg: #F5F7FB;
        --surface: #FFFFFF;
        --surface-2: #F8FAFC;
        --ink: #0F172A;
        --muted: #64748B;
        --line: #E2E8F0;
        --primary: #1D4ED8;
        --primary-soft: #DBEAFE;
        --success-soft: #D1FAE5;
        --shadow-sm: 0 1px 2px rgba(15, 23, 42, 0.06);
        --shadow-md: 0 10px 30px rgba(15, 23, 42, 0.08);
      }

      body {
        background: linear-gradient(180deg, #F8FAFC 0%, #F5F7FB 100%);
        color: var(--ink);
        overflow-y: auto;
      }

      .bslib-page-sidebar > .sidebar,
      .sidebar {
        background: rgba(255,255,255,0.92) !important;
        backdrop-filter: blur(10px);
        border-right: 1px solid var(--line);
        box-shadow: 8px 0 24px rgba(15, 23, 42, 0.04);
      }

      .card, .bslib-card, .bslib-value-box {
        border: 1px solid var(--line) !important;
        border-radius: 18px !important;
        background: var(--surface) !important;
        box-shadow: var(--shadow-sm);
        transition: transform 0.2s ease, box-shadow 0.2s ease, border-color 0.2s ease;
      }

      .card:hover, .bslib-card:hover, .bslib-value-box:hover {
        transform: translateY(-2px);
        box-shadow: var(--shadow-md);
        border-color: #CBD5E1 !important;
      }

      .card-header {
        background: linear-gradient(180deg, #FFFFFF 0%, #F8FAFC 100%) !important;
        color: var(--ink) !important;
        font-weight: 700;
        border-bottom: 1px solid var(--line) !important;
        border-top-left-radius: 18px !important;
        border-top-right-radius: 18px !important;
        min-height: 60px;
        display: flex;
        justify-content: space-between;
        align-items: center;
      }

      .card-body, .card-footer {
        background: transparent !important;
      }

      .card-footer {
        border-top: 1px solid var(--line) !important;
      }

      .chart-panel {
        background: #FFFFFF;
        border: 1px solid var(--line);
        border-radius: 18px;
        padding: 10px 14px 6px 14px;
        box-shadow: var(--shadow-sm);
      }

      .collapse-btn {
        color: var(--muted);
        background: #F8FAFC;
        border: 1px solid var(--line);
        width: 34px;
        height: 34px;
        border-radius: 10px;
        font-size: 14px;
        display: inline-flex;
        align-items: center;
        justify-content: center;
        cursor: pointer;
      }

      .collapse-btn:hover {
        color: var(--primary);
        background: var(--primary-soft);
        border-color: #BFDBFE;
      }

      .collapse-btn.collapsed {
        transform: rotate(-90deg);
      }

      .btn-primary {
        background: linear-gradient(180deg, #2563EB 0%, #1D4ED8 100%) !important;
        border-color: #1D4ED8 !important;
        box-shadow: 0 8px 20px rgba(37, 99, 235, 0.18);
        font-weight: 600;
      }

      .btn-outline-secondary {
        border-color: var(--line) !important;
        color: #334155 !important;
        background: #FFFFFF !important;
      }

      .btn-outline-secondary:hover {
        background: #F8FAFC !important;
        border-color: #CBD5E1 !important;
        color: #0F172A !important;
      }

      .form-control, .form-select, .selectize-input {
        border-radius: 12px !important;
        border: 1px solid var(--line) !important;
        min-height: 46px;
        box-shadow: none !important;
      }

      .form-control:focus, .form-select:focus, .selectize-input.focus {
        border-color: #93C5FD !important;
        box-shadow: 0 0 0 4px rgba(37, 99, 235, 0.12) !important;
      }

      .nav-tabs, .nav-underline {
        border-bottom-color: var(--line) !important;
      }

      .nav-underline .nav-link.active, .nav-tabs .nav-link.active {
        color: var(--primary) !important;
        border-color: transparent transparent var(--primary) transparent !important;
        font-weight: 700;
      }

      .bslib-value-box .value-box-title {
        color: var(--muted) !important;
        font-size: 0.92rem;
        font-weight: 600;
        letter-spacing: 0.01em;
      }

      .bslib-value-box .value-box-value {
        color: var(--ink) !important;
        font-size: 2rem;
        font-weight: 800;
      }

      .bslib-value-box .value-box-showcase {
        background: var(--primary-soft);
        color: var(--primary);
        border-radius: 14px;
        padding: 10px;
      }

      .rt-table {
        border: 0 !important;
      }

      .rt-search, .rt-pagination {
        margin-top: 10px;
      }

      .shiny-plotly-output, .rt-table {
        min-height: 320px;
      }

      .main-title {
        margin-bottom: 18px;
        padding: 6px 2px 2px 2px;
      }

      .main-title h1 {
        font-size: 1.85rem;
        font-weight: 800;
        color: var(--ink);
        margin: 0;
      }

      .main-title p {
        color: var(--muted);
        margin: 6px 0 0 0;
        font-size: 0.98rem;
      }
    ")),
    tags$link(
      rel = "stylesheet",
      href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/5.15.4/css/all.min.css"
    )
  ),
  
  tags$script(HTML("
    $(document).on('click', '.card-header .collapse-btn', function() {
      var cardBody = $(this).closest('.card').find('.card-body');
      $(this).toggleClass('collapsed');
      cardBody.slideToggle('fast');
    });
  ")),
  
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
    
    div(
      class = "main-title",
      tags$h1("Regulatory Intelligence Dashboard"),
      tags$p("A clean workspace for projects, submissions, approvals, and document tracking.")
    ),
    
    navset_card_tab(
      id = "main_tabs",
      
      nav_panel(
        title = "Dashboard",
        icon = icon("dashboard"),
        
        layout_columns(
          col_widths = c(4, 4, 4),
          value_box(title = "Total Projects", value = textOutput("total_projects_vb"), showcase = icon("briefcase"), theme = "info"),
          value_box(title = "Submitted Projects", value = textOutput("submitted_projects_vb"), showcase = icon("check-circle"), theme = "info"),
          value_box(title = "Approved Projects", value = textOutput("approved_projects_vb"), showcase = icon("award"), theme = "info")
        ),
        
        layout_columns(
          col_widths = c(6, 6),
          div(class = "chart-panel", plotlyOutput("plot_status")),
          div(class = "chart-panel", plotlyOutput("plot_region"))
        ),
        
        layout_columns(
          col_widths = c(6, 6),
          div(class = "chart-panel", plotlyOutput("plot_Country")),
          div(class = "chart-panel", plotlyOutput("plot_Manufacturer"))
        ),
        
        layout_columns(
          col_widths = c(6, 6),
          div(class = "chart-panel", plotlyOutput("plot_Product")),
          div(class = "chart-panel", plotlyOutput("plot_Partner"))
        )
      ),
      
      nav_panel(
        title = "Projects Overview",
        icon = icon("table"),
        card(
          card_header("Project Details", tags$button(class = "collapse-btn", icon("chevron-down"))),
          card_body(
            navset_card_underline(
              nav_panel("Projects Table", reactableOutput("Table_1"))
            )
          ),
          card_footer(
            div(
              class = "d-flex justify-content-end",
              downloadButton("download1", "Export CSV", icon = icon("download"), class = "btn-sm btn-outline-secondary")
            )
          )
        )
      ),
      
      nav_panel(
        title = "Regulatory Documents",
        icon = icon("file-alt"),
        card(
          card_header("Regulatory Document Details", tags$button(class = "collapse-btn", icon("chevron-down"))),
          card_body(
            navset_card_underline(
              nav_panel("Regulatory Table", reactableOutput("Table_2"))
            )
          ),
          card_footer(
            div(
              class = "d-flex justify-content-end",
              downloadButton("download2", "Export CSV", icon = icon("download"), class = "btn-sm btn-outline-secondary")
            )
          )
        )
      )
      # ,
      # nav_panel(
      #   title = "Pending Documents",
      #   icon = icon("hourglass-start"),
      #   card(
      #     card_header("Pending Document Details", tags$button(class = "collapse-btn", icon("chevron-down"))),
      #     card_body(
      #       navset_card_underline(
      #         nav_panel("Pending Table", reactableOutput("Table_3"))
      #       )
      #     ),
      #     card_footer(
      #       div(
      #         class = "d-flex justify-content-end",
      #         downloadButton("download3", "Export CSV", icon = icon("download"), class = "btn-sm btn-outline-secondary")
      #       )
      #     )
      #   )
      # )
    )
  )
)

# --- Server ---
server <- function(input, output, session) {
  
  # Handles real dates, Excel serial numbers stored as text, and "YYYY-MM-DD" text
  parse_excel_date <- function(x) {
    if (inherits(x, c("Date", "POSIXt"))) return(as.Date(x))
    
    x <- trimws(as.character(x))
    out <- as.Date(rep(NA_character_, length(x)))
    
    serial <- grepl("^[0-9]+([.][0-9]+)?$", x)
    out[serial] <- as.Date(floor(as.numeric(x[serial])), origin = "1899-12-30")
    
    iso <- grepl("^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}", x)
    out[iso] <- as.Date(x[iso], format = "%Y-%m-%d")
    
    bad <- !is.na(x) & x != "" & is.na(out)
    if (any(bad)) {
      warning("Unrecognised date values: ", paste(unique(x[bad]), collapse = ", "))
    }
    
    out
  }
  
  format_date_columns <- function(df) {
    date_like <- names(df)[grepl("date", names(df), ignore.case = TRUE)]
    
    for (nm in date_like) {
      df[[nm]] <- parse_excel_date(df[[nm]])
    }
    
    df
  }
  
  reactable_date_columns <- function(df) {
    date_like <- names(df)[grepl("date", names(df), ignore.case = TRUE)]
    cols <- list()
    
    for (nm in date_like) {
      cols[[nm]] <- colDef(
        cell = function(value) {
          if (is.null(value)) return("")
          if (length(value) == 0) return("")
          if (all(is.na(value))) return("")
          
          if (inherits(value, c("Date", "POSIXct", "POSIXt", "POSIXlt"))) {
            return(format(as.Date(value), "%Y-%B-%d"))
          }
          
          value_chr <- as.character(value)
          
          if (length(value_chr) == 0 || is.na(value_chr) || trimws(value_chr) == "") {
            return("")
          }
          
          parsed_date <- suppressWarnings(as.Date(value_chr))
          if (!is.na(parsed_date)) {
            return(format(parsed_date, "%Y-%B-%d"))
          }
          
          parsed_datetime <- suppressWarnings(as.POSIXct(value_chr, tz = "UTC"))
          if (!is.na(parsed_datetime)) {
            return(format(as.Date(parsed_datetime), "%Y-%B-%d"))
          }
          
          value_chr
        }
      )
    }
    
    cols
  }
  
  data_Projects_raw <- reactive({
    req(input$file_3)
    read_xlsx(input$file_3$datapath, sheet = "Projects") %>%
      filter(!is.na(Country)) %>%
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
      filter(!is.na(Project_ID)) %>%
      select("Project_ID", "Requested_file", "Request_date", "Deadline_date", "Reception_date") %>%
      filter(!is.na(Project_ID))
  })
  
  data_Pending_raw <- reactive({
    req(input$file_3)
    read_xlsx(input$file_3$datapath, sheet = "Remaining_document") %>%
      filter(!is.na(Project_ID)) %>%
      select("Project_ID", "Request_type", "Document_type", "Recivieng_request_date", "Deadline_date", "Reception_date") %>%
      filter(!is.na(Project_ID))
  })
  
  output$Project_ID_ui_1 <- renderUI({
    req(data_Projects_raw())
    choices <- unique(data_Projects_raw()$Project_ID)
    selectInput("Project_ID_1", "Select Project ID", choices = c("All projects", choices), multiple = TRUE, selected = "All projects")
  })
  
  d1_1 <- reactive({
    d <- data_Projects_raw()
    if (!is.null(input$Project_ID_1) && !("All projects" %in% input$Project_ID_1)) {
      d <- d %>% filter(Project_ID %in% input$Project_ID_1)
    }
    d
  })
  
  output$Manufacturer_ui_1 <- renderUI({
    req(d1_1())
    choices <- unique(d1_1()$Manufacturer)
    selectInput("Manufacturer_1", "Select Manufacturer", choices = c("All manufacturers", choices), multiple = TRUE, selected = "All manufacturers")
  })
  
  d2_2 <- reactive({
    d <- d1_1()
    if (!is.null(input$Manufacturer_1) && !("All manufacturers" %in% input$Manufacturer_1)) {
      d <- d %>% filter(Manufacturer %in% input$Manufacturer_1)
    }
    d
  })
  
  output$Product_ui_1 <- renderUI({
    req(d2_2())
    choices <- unique(d2_2()$Product)
    selectInput("Product_1", "Select Product", choices = c("All Products", choices), multiple = TRUE, selected = "All Products")
  })
  
  d3_3 <- reactive({
    d <- d2_2()
    if (!is.null(input$Product_1) && !("All Products" %in% input$Product_1)) {
      d <- d %>% filter(Product %in% input$Product_1)
    }
    d
  })
  
  output$Region_ui_1 <- renderUI({
    req(d3_3())
    choices <- unique(d3_3()$Region)
    selectInput("Region_1", "Select Region", choices = c("All Regions", choices), multiple = TRUE, selected = "All Regions")
  })
  
  d4 <- reactive({
    d <- d3_3()
    if (!is.null(input$Region_1) && !("All Regions" %in% input$Region_1)) {
      d <- d %>% filter(Region %in% input$Region_1)
    }
    d
  })
  
  output$Country_ui_1 <- renderUI({
    req(d4())
    choices <- unique(d4()$Country)
    selectInput("Country_1", "Select Country", choices = c("All Countries", choices), multiple = TRUE, selected = "All Countries")
  })
  
  d5 <- reactive({
    d <- d4()
    if (!is.null(input$Country_1) && !("All Countries" %in% input$Country_1)) {
      d <- d %>% filter(Country %in% input$Country_1)
    }
    d
  })
  
  output$Partner_ui_1 <- renderUI({
    req(d5())
    choices <- unique(d5()$Partner)
    selectInput("Partner_1", "Select Partner", choices = c("All Partners", choices), multiple = TRUE, selected = "All Partners")
  })
  
  d6 <- reactive({
    d <- d5()
    if (!is.null(input$Partner_1) && !("All Partners" %in% input$Partner_1)) {
      d <- d %>% filter(Partner %in% input$Partner_1)
    }
    d
  })
  
  output$RA_Person_ui_1 <- renderUI({
    req(d6())
    choices <- unique(d6()$RA_Person)
    selectInput("RA_Person_1", "Select RA Person", choices = c("All RA Persons", choices), multiple = TRUE, selected = "All RA Persons")
  })
  
  data_Projects_1 <- eventReactive(input$calcButton_1, {
    d <- d6()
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
      textposition = "inside",
      textinfo = "percent+label",
      hoverinfo = "text",
      text = ~paste(count, "projects"),
      marker = list(colors = brewer.pal(n = max(3, nrow(p_data)), name = "Blues"))
    ) %>%
      layout(title = list(text = "Projects by Registration Status"), showlegend = FALSE)
  })
  
  output$plot_region <- renderPlotly({
    req(data_Projects_1())
    p_data <- data_Projects_1() %>%
      group_by(Region) %>%
      summarise(
        total_count = n(),
        approved_count = sum(Registration_result == "Approved", na.rm = TRUE),
        .groups = "drop"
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
      labs(title = "Projects by Region", x = "Number of Projects", y = NULL) +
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
        .groups = "drop"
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
      labs(title = "Top 10 Countries by Project Count", x = "Number of Projects", y = NULL) +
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
      hoverinfo = "text",
      text = ~paste(count, "projects")
    ) %>%
      layout(
        title = list(text = "Projects by Manufacturer"),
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
        .groups = "drop"
      ) %>%
      slice_max(order_by = total_count, n = 10) %>%
      mutate(Product = fct_reorder(coalesce(Product, "N/A"), total_count))
    
    p <- ggplot(p_data, aes(
      y = Product,
      text = paste(
        "Product:", Product,
        "<br>Total Projects:", total_count,
        "<br>Approved Projects:", approved_count
      )
    )) +
      geom_col(aes(x = total_count), fill = "#a6bddb", alpha = 0.8) +
      geom_col(aes(x = approved_count), fill = "#3498db") +
      labs(title = "Top 10 Products by Project Count", x = "Number of Projects", y = "Product") +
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
        .groups = "drop"
      ) %>%
      slice_max(order_by = total_count, n = 10) %>%
      mutate(Partner = fct_reorder(coalesce(Partner, "N/A"), total_count))
    
    p <- ggplot(p_data, aes(
      y = Partner,
      text = paste(
        "Partner:", Partner,
        "<br>Total Projects:", total_count,
        "<br>Approved Projects:", approved_count
      )
    )) +
      geom_col(aes(x = total_count), fill = "#a6bddb", alpha = 0.8) +
      geom_col(aes(x = approved_count), fill = "#3498db") +
      labs(title = "Top 10 Partners by Project Count", x = "Number of Projects", y = "Partner") +
      theme_minimal(base_size = 12) +
      theme(legend.position = "none", panel.grid.major.y = element_blank())
    
    ggplotly(p, tooltip = "text")
  })
  
  d1 <- reactive({
    req(data_Projects_1())
    data_Projects_1() %>%
      relocate(Registration_result, .after = Real_registration_date) %>%
      format_date_columns()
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
      columns = reactable_date_columns(d1()),
      theme = reactableTheme(
        borderColor = "#E2E8F0",
        stripedColor = "#F8FAFC",
        highlightColor = "#EFF6FF",
        cellPadding = "10px 12px",
        style = list(fontSize = "0.92rem")
      )
    )
  })
  
  output$download1 <- downloadHandler(
    filename = function() paste("Projects-", Sys.Date(), ".csv", sep = ""),
    content = function(file) write.csv(d1(), file, row.names = FALSE)
  )
  
  d2 <- reactive({
    req(data_RA_1())
    data_RA_1() %>%
      left_join(data_Projects_1() %>% select(Project_ID, Share_with_partner_date)) %>%
      format_date_columns()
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
      columns = reactable_date_columns(d2()),
      theme = reactableTheme(
        borderColor = "#E2E8F0",
        stripedColor = "#F8FAFC",
        highlightColor = "#EFF6FF",
        cellPadding = "10px 12px",
        style = list(fontSize = "0.92rem")
      )
    )
  })
  
  output$download2 <- downloadHandler(
    filename = function() paste("Regulatory_Docs-", Sys.Date(), ".csv", sep = ""),
    content = function(file) write.csv(d2(), file, row.names = FALSE)
  )
  
  # d3 <- reactive({
  #   req(data_Pending_1())
  #   data_Pending_1() %>%
  #     format_date_columns()
  # })
  # 
  # output$Table_3 <- renderReactable({
  #   req(d3())
  #   reactable(
  #     d3(),
  #     searchable = TRUE,
  #     filterable = TRUE,
  #     highlight = TRUE,
  #     bordered = TRUE,
  #     striped = TRUE,
  #     defaultPageSize = 10,
  #     columns = reactable_date_columns(d3()),
  #     theme = reactableTheme(
  #       borderColor = "#E2E8F0",
  #       stripedColor = "#F8FAFC",
  #       highlightColor = "#EFF6FF",
  #       cellPadding = "10px 12px",
  #       style = list(fontSize = "0.92rem")
  #     )
  #   )
  # })
  # 
  # output$download3 <- downloadHandler(
  #   filename = function() paste("Pending_Docs-", Sys.Date(), ".csv", sep = ""),
  #   content = function(file) write.csv(d3(), file, row.names = FALSE)
  # )
}

shinyApp(ui = ui, server = server)