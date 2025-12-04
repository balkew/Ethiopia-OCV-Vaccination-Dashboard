# ETHIOPIA OCV VACCINATION DASHBOARD
# Deployment-ready version with Feedback

# Load required libraries
library(shiny)
library(shinydashboard)
library(leaflet)
library(plotly)
library(dplyr)
library(readr)
library(lubridate)
library(DT)

# Set working directory and file path
setwd("D:/DesktopD/Onedrive/Desktop/DEK02092025/intro_course/ebola/data")
DATA_PATH <- "OCV_Report.csv"

# Deploy using rsconnect
library(rsconnect)
deployApp(appFile = "OCV_Campaign_Dashboard.R", appName = "OCV_Vaccination")

# Data loading function
load_ocv_data <- function() {
  tryCatch({
    if (file.exists(DATA_PATH)) {
      message("Loading data from: ", DATA_PATH)
      
      # Read CSV
      data <- read_csv(DATA_PATH, show_col_types = FALSE, 
                       na = c("", "NA", " ", "N/A"),
                       locale = locale(grouping_mark = ","))
      
      # Clean column names
      clean_names <- names(data)
      clean_names <- trimws(clean_names)
      clean_names <- gsub("[^[:alnum:]]+", ".", clean_names)
      clean_names <- gsub("^\\.|\\.$", "", clean_names)
      clean_names <- gsub("\\.+", ".", clean_names)
      names(data) <- clean_names
      
      # Create clean data frame
      data_clean <- data %>%
        rename(
          Region = any_of(c("Region")),
          Zone = any_of(c("Zone")),
          Wereda = any_of(c("Wereda")),
          Date = any_of(c("Date")),
          Latitude = any_of(c("Latitude")),
          Longitude = any_of(c("Longitude")),
          OCV.doses.Allocated = any_of(c("OCV.doses.Allocated")),
          Total.Target.population = any_of(c("Total.Target.population")),
          Total.Vaccinated.for.OCV = any_of(c("Total.Vaccinated.for.OCV")),
          Cumulative.Coverage = any_of(c("Cumulative.Coverage.")),
          Total.Adverse.Events = any_of(c("Total"))
        ) %>%
        mutate(
          # Convert numeric columns
          across(c(OCV.doses.Allocated, Total.Target.population, Total.Vaccinated.for.OCV),
                 ~ as.numeric(gsub(",", "", .))),
          
          # Handle coverage
          Cumulative.Coverage = as.numeric(gsub("%", "", Cumulative.Coverage)),
          
          # Convert coordinates
          Latitude = as.numeric(Latitude),
          Longitude = as.numeric(Longitude),
          
          # Convert date
          Date = mdy(Date),
          
          # Calculate metrics
          Utilization.Rate = ifelse(OCV.doses.Allocated > 0,
                                    Total.Vaccinated.for.OCV / OCV.doses.Allocated,
                                    0),
          
          # Coverage Status
          Coverage.Status = case_when(
            Cumulative.Coverage >= 90 ~ "Excellent (≥90%)",
            Cumulative.Coverage >= 70 ~ "Good (70-89%)",
            Cumulative.Coverage >= 50 ~ "Fair (50-69%)",
            TRUE ~ "Needs Improvement (<50%)"
          )
        ) %>%
        # Replace NA values
        mutate(across(where(is.numeric), ~ ifelse(is.na(.), 0, .))) %>%
        filter(!is.na(Region), OCV.doses.Allocated > 0)
      
      # Handle missing coordinates
      region_coords <- list(
        "Tigray" = c(13.5742, 39.1150),
        "Amhara" = c(11.8251, 37.8082),
        "Oromia" = c(8.5262, 40.6347),
        "SNNP" = c(6.5157, 36.9541),
        "Sidama" = c(6.8282, 38.5113),
        "Afar" = c(11.7559, 41.0080),
        "Somali" = c(7.1162, 44.2602),
        "Benishangul-Gumuz" = c(10.6404, 35.7364),
        "Gambela" = c(8.1284, 34.4674),
        "Harari" = c(9.3132, 42.1182)
      )
      
      data_clean <- data_clean %>%
        mutate(
          Latitude = ifelse(is.na(Latitude) | Latitude == 0,
                            sapply(Region, function(r) {
                              if (!is.null(region_coords[[r]])) region_coords[[r]][1] else 9.145
                            }),
                            Latitude),
          Longitude = ifelse(is.na(Longitude) | Longitude == 0,
                             sapply(Region, function(r) {
                               if (!is.null(region_coords[[r]])) region_coords[[r]][2] else 40.4897
                             }),
                             Longitude)
        )
      
      message("Data loaded: ", nrow(data_clean), " rows")
      return(data_clean)
      
    } else {
      stop("Data file not found")
    }
  }, error = function(e) {
    stop(paste("Error loading data:", e$message))
  })
}

# Load data
ocv_data <- load_ocv_data()

# CSS for feedback button
feedback_css <- "
/* Feedback Button Styles */
.feedback-btn {
  position: fixed;
  bottom: 20px;
  right: 20px;
  z-index: 1000;
  background: linear-gradient(135deg, #078930 0%, #0D5B26 100%);
  color: white;
  border: none;
  border-radius: 50px;
  padding: 12px 24px;
  font-weight: bold;
  box-shadow: 0 4px 12px rgba(0,0,0,0.3);
  transition: all 0.3s ease;
  cursor: pointer;
}

.feedback-btn:hover {
  transform: translateY(-2px);
  box-shadow: 0 6px 16px rgba(0,0,0,0.4);
  background: linear-gradient(135deg, #0D5B26 0%, #078930 100%);
}

.feedback-btn i {
  margin-right: 8px;
}

/* Modal Styles */
.modal-header {
  background: linear-gradient(135deg, #078930 0%, #0D5B26 100%);
  color: white;
  border-radius: 10px 10px 0 0;
}

.modal-title {
  font-weight: bold;
}

.modal-body {
  padding: 20px;
}

/* Form Styles */
.feedback-form .form-group {
  margin-bottom: 15px;
}

.feedback-form label {
  font-weight: 600;
  color: #333;
  margin-bottom: 5px;
  display: block;
}

.feedback-form textarea {
  resize: vertical;
  min-height: 100px;
}

.feedback-form select {
  width: 100%;
  padding: 8px;
  border-radius: 4px;
  border: 1px solid #ddd;
}

/* Status message */
.feedback-status {
  padding: 15px;
  border-radius: 5px;
  margin: 10px 0;
  text-align: center;
  font-weight: 600;
}

.feedback-success {
  background-color: #d4edda;
  color: #155724;
  border: 1px solid #c3e6cb;
}

.feedback-error {
  background-color: #f8d7da;
  color: #721c24;
  border: 1px solid #f5c6cb;
}
"

# UI
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(
    title = tags$span(icon("shield-alt"), "EPHI OCV DASHBOARD", 
                      style = "font-weight: 700; color: white;"),
    titleWidth = 300
  ),
  
  dashboardSidebar(
    width = 250,
    sidebarMenu(
      menuItem("Dashboard", tabName = "dashboard", icon = icon("dashboard"), selected = TRUE),
      menuItem("Map", tabName = "map", icon = icon("map")),
      menuItem("Data", tabName = "data", icon = icon("table")),
      
      hr(),
      h4("FILTERS", style = "color: #FCDD09; padding: 10px; margin: 0; font-size: 12px;"),
      
      selectInput("region_filter", "Select Region:", 
                  choices = c("All Regions", unique(ocv_data$Region)),
                  selected = "All Regions"),
      
      selectInput("woreda_filter", "Select Woreda:", 
                  choices = c("All Woredas", unique(ocv_data$Wereda)),
                  selected = "All Woredas"),
      
      sliderInput("coverage_filter", "Coverage Range:",
                  min = 0, max = 100, value = c(0, 100),
                  post = "%"),
      
      hr(),
      h4("DATA CONTROLS", style = "color: #FCDD09; padding: 10px; margin: 0; font-size: 12px;"),
      
      actionButton("refresh", "Refresh Data", 
                   icon = icon("sync"),
                   class = "btn-success",
                   style = "width: 90%; margin: 0 5%;"),
      
      div(
        style = "color: white; font-size: 12px; padding: 10px;",
        textOutput("data_summary")
      )
    )
  ),
  
  dashboardBody(
    # Include CSS
    tags$head(
      tags$style(HTML("
        body { font-family: Arial, sans-serif; }
        .box { border-radius: 5px; margin-bottom: 15px; }
        .leaflet-container { border-radius: 5px; }
        .skin-blue .main-header .logo {
          background: linear-gradient(135deg, #0F172A 0%, #078930 100%);
          font-weight: 700;
          font-size: 18px;
          border-bottom: 2px solid #FCDD09;
        }
        .skin-blue .main-header .navbar {
          background: linear-gradient(90deg, #078930 0%, #0D5B26 100%);
        }
        .content-wrapper {
          background: linear-gradient(135deg, #f8f9fa 0%, #e9ecef 100%);
        }
      ")),
      tags$style(HTML(feedback_css))
    ),
    
    # Floating Feedback Button
    tags$div(
      actionButton("feedback_btn", 
                   label = tagList(icon("envelope"), "Feedback"),
                   class = "feedback-btn"),
      style = "position: fixed; bottom: 20px; right: 20px; z-index: 1000;"
    ),
    
    tabItems(
      tabItem(tabName = "dashboard",
              fluidRow(
                valueBoxOutput("total_allocated", width = 3),
                valueBoxOutput("total_vaccinated", width = 3),
                valueBoxOutput("national_coverage", width = 3),
                valueBoxOutput("campaign_efficiency", width = 3)
              ),
              
              fluidRow(
                box(width = 8, 
                    title = "Vaccination Coverage Map",
                    status = "primary",
                    solidHeader = TRUE,
                    leafletOutput("map", height = "400px")),
                box(width = 4,
                    title = "Performance Overview",
                    status = "info",
                    solidHeader = TRUE,
                    plotlyOutput("pie_chart", height = "200px"),
                    plotlyOutput("regional_chart", height = "200px"))
              ),
              
              fluidRow(
                box(width = 6,
                    title = "Top Performing Woredas",
                    status = "success",
                    solidHeader = TRUE,
                    plotlyOutput("top_woredas", height = "300px")),
                box(width = 6,
                    title = "Woredas Needing Support",
                    status = "danger",
                    solidHeader = TRUE,
                    plotlyOutput("bottom_woredas", height = "300px"))
              )
      ),
      
      tabItem(tabName = "map",
              box(width = 12,
                  title = "Interactive Campaign Map",
                  status = "primary",
                  solidHeader = TRUE,
                  leafletOutput("full_map", height = "550px"))
      ),
      
      tabItem(tabName = "data",
              box(width = 12,
                  title = "Data Explorer",
                  status = "primary",
                  solidHeader = TRUE,
                  DTOutput("data_table"),
                  br(),
                  downloadButton("download", "Download Data", class = "btn-success"))
      )
    )
  )
)

# Server
server <- function(input, output, session) {
  
  rv <- reactiveValues(
    data = ocv_data,
    last_refresh = Sys.time()
  )
  
  # Refresh data
  observeEvent(input$refresh, {
    showNotification("Refreshing data...", type = "info")
    tryCatch({
      rv$data <- load_ocv_data()
      rv$last_refresh <- Sys.time()
      
      # Update filter choices
      updateSelectInput(session, "region_filter", 
                        choices = c("All Regions", unique(rv$data$Region)),
                        selected = input$region_filter)
      
      updateSelectInput(session, "woreda_filter", 
                        choices = c("All Woredas", unique(rv$data$Wereda)),
                        selected = input$woreda_filter)
      
      showNotification("Data refreshed successfully!", type = "success", duration = 3)
    }, error = function(e) {
      showNotification(paste("Error refreshing data:", e$message), type = "error")
    })
  })
  
  # Data summary
  output$data_summary <- renderText({
    data <- rv$data
    paste("Last update:", format(rv$last_refresh, "%H:%M:%S"),
          "\nRegions:", length(unique(data$Region)),
          "\nWoredas:", length(unique(data$Wereda)))
  })
  
  # Filtered data
  filtered_data <- reactive({
    data <- rv$data
    
    if (input$region_filter != "All Regions") {
      data <- data %>% filter(Region == input$region_filter)
    }
    
    if (input$woreda_filter != "All Woredas") {
      data <- data %>% filter(Wereda == input$woreda_filter)
    }
    
    data <- data %>% 
      filter(Cumulative.Coverage >= input$coverage_filter[1],
             Cumulative.Coverage <= input$coverage_filter[2])
    
    data
  })
  
  # Value boxes
  output$total_allocated <- renderValueBox({
    data <- filtered_data()
    total <- sum(data$OCV.doses.Allocated, na.rm = TRUE)
    valueBox(
      value = format(total, big.mark = ","),
      subtitle = "TOTAL DOSES ALLOCATED",
      icon = icon("syringe"),
      color = "green"
    )
  })
  
  output$total_vaccinated <- renderValueBox({
    data <- filtered_data()
    total <- sum(data$Total.Vaccinated.for.OCV, na.rm = TRUE)
    valueBox(
      value = format(total, big.mark = ","),
      subtitle = "PEOPLE VACCINATED",
      icon = icon("user-check"),
      color = "blue"
    )
  })
  
  output$national_coverage <- renderValueBox({
    data <- filtered_data()
    total_vacc <- sum(data$Total.Vaccinated.for.OCV, na.rm = TRUE)
    total_alloc <- sum(data$OCV.doses.Allocated, na.rm = TRUE)
    coverage <- ifelse(total_alloc > 0, (total_vacc / total_alloc) * 100, 0)
    
    color <- ifelse(coverage >= 70, "green", 
                    ifelse(coverage >= 50, "yellow", "red"))
    
    valueBox(
      value = paste0(round(coverage, 1), "%"),
      subtitle = "NATIONAL COVERAGE RATE",
      icon = icon("percent"),
      color = color
    )
  })
  
  output$campaign_efficiency <- renderValueBox({
    data <- filtered_data()
    efficiency <- mean(data$Utilization.Rate, na.rm = TRUE) * 100
    
    color <- ifelse(efficiency > 80, "green", 
                    ifelse(efficiency > 60, "yellow", "red"))
    
    valueBox(
      value = paste0(round(efficiency, 1), "%"),
      subtitle = "CAMPAIGN EFFICIENCY",
      icon = icon("bolt"),
      color = color
    )
  })
  
  # Maps
  output$map <- renderLeaflet({
    data <- filtered_data()
    
    if (nrow(data) == 0) {
      return(leaflet() %>% 
               addTiles() %>% 
               setView(lng = 38.5, lat = 9.0, zoom = 6) %>%
               addControl("No data available for current filters", position = "topright"))
    }
    
    pal <- colorNumeric(c("#EF4444", "#F59E0B", "#10B981"), 
                        domain = c(0, 100))
    
    leaflet(data) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addCircleMarkers(
        lng = ~Longitude, lat = ~Latitude,
        radius = ~sqrt(pmax(Total.Vaccinated.for.OCV, 1))/50 + 5,
        color = ~pal(Cumulative.Coverage),
        fillOpacity = 0.7, weight = 1,
        popup = ~paste(
          "<div style='font-family: Arial, sans-serif;'>",
          "<b style='color: #078930;'>", Wereda, "</b><br>",
          "<hr style='margin: 5px 0;'>",
          "<b>Region:</b> ", Region, "<br>",
          "<b>Zone:</b> ", Zone, "<br>",
          "<b>Date:</b> ", format(Date, "%Y-%m-%d"), "<br>",
          "<b>Coverage:</b> <span style='color:", 
          case_when(
            Cumulative.Coverage >= 70 ~ "#10B981",
            Cumulative.Coverage >= 50 ~ "#F59E0B",
            TRUE ~ "#EF4444"
          ),
          "; font-weight: bold;'>", round(Cumulative.Coverage, 1), "%</span><br>",
          "<b>Vaccinated:</b> ", format(Total.Vaccinated.for.OCV, big.mark = ","), "<br>",
          "<b>Allocated:</b> ", format(OCV.doses.Allocated, big.mark = ","), "<br>",
          "<b>Status:</b> ", Coverage.Status,
          "</div>"
        )
      ) %>%
      addLegend("bottomright", pal = pal, values = ~Cumulative.Coverage,
                title = "Coverage Rate", labFormat = labelFormat(suffix = "%"),
                opacity = 1) %>%
      setView(lng = 38.5, lat = 9.0, zoom = 6)
  })
  
  output$full_map <- renderLeaflet({
    data <- filtered_data()
    
    if (nrow(data) == 0) {
      return(leaflet() %>% 
               addTiles() %>% 
               setView(lng = 38.5, lat = 9.0, zoom = 6))
    }
    
    pal <- colorFactor(c("#10B981", "#F59E0B", "#EF4444", "#7C3AED"),
                       domain = data$Coverage.Status)
    
    leaflet(data) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addCircleMarkers(
        lng = ~Longitude, lat = ~Latitude,
        radius = ~sqrt(pmax(Total.Vaccinated.for.OCV, 1))/40 + 6,
        color = ~pal(Coverage.Status),
        fillOpacity = 0.7, weight = 1,
        popup = ~paste(
          "<div style='font-family: Arial, sans-serif;'>",
          "<b style='color: #078930;'>", Wereda, "</b><br>",
          "<hr style='margin: 5px 0;'>",
          "<b>Region:</b> ", Region, "<br>",
          "<b>Zone:</b> ", Zone, "<br>",
          "<b>Coverage:</b> ", round(Cumulative.Coverage, 1), "%<br>",
          "<b>Status:</b> <span style='color:", 
          case_when(
            Coverage.Status == "Excellent (≥90%)" ~ "#10B981",
            Coverage.Status == "Good (70-89%)" ~ "#F59E0B",
            Coverage.Status == "Fair (50-69%)" ~ "#EF4444",
            TRUE ~ "#7C3AED"
          ),
          "; font-weight: bold;'>", Coverage.Status, "</span><br>",
          "<b>Vaccinated:</b> ", format(Total.Vaccinated.for.OCV, big.mark = ","),
          "</div>"
        )
      ) %>%
      addLegend("bottomright", pal = pal, values = ~Coverage.Status,
                title = "Performance Status", opacity = 1) %>%
      setView(lng = 38.5, lat = 9.0, zoom = 6)
  })
  
  # Charts
  output$pie_chart <- renderPlotly({
    data <- filtered_data()
    
    if (nrow(data) == 0) return(plotly_empty())
    
    status_count <- data %>% count(Coverage.Status)
    
    plot_ly(status_count, labels = ~Coverage.Status, values = ~n,
            type = 'pie', textinfo = 'label+percent',
            marker = list(colors = c("#10B981", "#F59E0B", "#EF4444", "#7C3AED"))) %>%
      layout(showlegend = TRUE, margin = list(t = 20, b = 20))
  })
  
  output$regional_chart <- renderPlotly({
    data <- filtered_data()
    
    if (nrow(data) == 0) return(plotly_empty())
    
    regional_summary <- data %>%
      group_by(Region) %>%
      summarise(Coverage = mean(Cumulative.Coverage, na.rm = TRUE)) %>%
      arrange(desc(Coverage))
    
    plot_ly(regional_summary, x = ~Region, y = ~Coverage, type = 'bar',
            marker = list(color = '#078930'),
            text = ~paste0(round(Coverage, 1), "%"),
            textposition = 'outside') %>%
      layout(xaxis = list(title = "", tickangle = 45), 
             yaxis = list(title = "Coverage (%)"))
  })
  
  output$top_woredas <- renderPlotly({
    data <- filtered_data() %>%
      arrange(desc(Cumulative.Coverage)) %>%
      head(10)
    
    if (nrow(data) == 0) return(plotly_empty())
    
    plot_ly(data, x = ~Cumulative.Coverage, y = ~reorder(Wereda, Cumulative.Coverage),
            type = 'bar', orientation = 'h',
            marker = list(color = '#078930'),
            text = ~paste0(round(Cumulative.Coverage, 1), "%"),
            textposition = 'outside') %>%
      layout(xaxis = list(title = "Coverage (%)", range = c(0, 100)),
             yaxis = list(title = ""))
  })
  
  output$bottom_woredas <- renderPlotly({
    data <- filtered_data() %>%
      arrange(Cumulative.Coverage) %>%
      head(10)
    
    if (nrow(data) == 0) return(plotly_empty())
    
    plot_ly(data, x = ~Cumulative.Coverage, y = ~reorder(Wereda, -Cumulative.Coverage),
            type = 'bar', orientation = 'h',
            marker = list(color = '#DA121A'),
            text = ~paste0(round(Cumulative.Coverage, 1), "%"),
            textposition = 'outside') %>%
      layout(xaxis = list(title = "Coverage (%)", range = c(0, 100)),
             yaxis = list(title = ""))
  })
  
  # Data table
  output$data_table <- renderDT({
    data <- filtered_data() %>%
      select(Region, Zone, Wereda, Date, OCV.doses.Allocated,
             Total.Vaccinated.for.OCV, Cumulative.Coverage, Coverage.Status, Utilization.Rate)
    
    datatable(data, 
              extensions = c('Buttons', 'Scroller'),
              options = list(
                dom = 'Bfrtip',
                buttons = c('copy', 'csv', 'excel'),
                scrollX = TRUE,
                scrollY = "500px",
                scroller = TRUE,
                pageLength = 10
              ),
              rownames = FALSE,
              caption = paste('OCV Vaccination Data - Last updated:', format(rv$last_refresh, "%Y-%m-%d %H:%M:%S"))) %>%
      formatPercentage(c('Cumulative.Coverage', 'Utilization.Rate'), 1) %>%
      formatRound(c('OCV.doses.Allocated', 'Total.Vaccinated.for.OCV'), 0) %>%
      formatDate('Date', method = 'toDateString')
  })
  
  # Download
  output$download <- downloadHandler(
    filename = function() {
      paste("ephi-ocv-data-", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write_csv(filtered_data(), file)
    }
  )
  
  # FEEDBACK FEATURE
  observeEvent(input$feedback_btn, {
    showModal(modalDialog(
      title = div(icon("envelope"), " Send Feedback"),
      easyClose = TRUE,
      size = "m",
      footer = NULL,
      
      div(class = "feedback-form",
          textAreaInput("feedback_message", "Your feedback or issue:",
                        placeholder = "Please describe any issues, suggestions, or feedback about the dashboard...",
                        rows = 5),
          
          textInput("feedback_email", "Your email (optional):",
                    placeholder = "your.email@example.com"),
          
          selectInput("feedback_type", "Type of feedback:",
                      choices = c("Bug Report", "Feature Request", 
                                  "Data Issue", "General Feedback", "Other")),
          
          br(),
          div(
            style = "text-align: center;",
            actionButton("submit_feedback", "Submit Feedback", 
                         icon = icon("paper-plane"),
                         class = "btn-success",
                         style = "margin-right: 10px;"),
            modalButton("Cancel")
          )
      )
    ))
  })
  
  # Submit feedback
  observeEvent(input$submit_feedback, {
    # Validate message
    if (is.null(input$feedback_message) || input$feedback_message == "") {
      showNotification("Please enter a feedback message.", type = "error")
      return()
    }
    
    # Create email content
    email_subject <- paste("OCV Dashboard Feedback:", input$feedback_type)
    email_body <- paste(
      "Feedback Type:", input$feedback_type, "\n\n",
      "Message:\n", input$feedback_message, "\n\n",
      "From:", ifelse(input$feedback_email == "", "Anonymous", input$feedback_email), "\n",
      "Date:", Sys.time(), "\n",
      "Dashboard URL: [Your Dashboard URL Here]"
    )
    
    # Create mailto link
    mailto_link <- paste0(
      "mailto:b.balkewbelay21@gmail.com",
      "?subject=", URLencode(email_subject),
      "&body=", URLencode(email_body)
    )
    
    # Open email client
    js_code <- paste0("window.open('", mailto_link, "', '_blank');")
    runjs(js_code)
    
    # Close modal and show confirmation
    removeModal()
    
    showModal(modalDialog(
      title = div(icon("check-circle"), " Thank You!"),
      easyClose = TRUE,
      size = "m",
      
      div(
        style = "text-align: center; padding: 20px;",
        tags$h4("Feedback Submitted Successfully", style = "color: #078930;"),
        tags$p("Your feedback has been recorded and an email has been prepared."),
        tags$p("Please check your email client to send the message."),
        tags$hr(),
        tags$p("For immediate assistance:"),
        tags$p(tags$b("Contact: "), "b.balkewbelay21@gmail.com")
      ),
      
      footer = modalButton("Close")
    ))
  })
}

# Run app
shinyApp(ui, server)
