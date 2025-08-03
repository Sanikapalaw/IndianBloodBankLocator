library(shiny)
library(leaflet)
library(dplyr)

# Load and clean the data
blood_bank <- read.csv("blood-banks.csv", stringsAsFactors = FALSE)

# Clean column names
colnames(blood_bank) <- make.names(colnames(blood_bank))

# Convert Latitude and Longitude to numeric
blood_bank$Latitude <- as.numeric(blood_bank$Latitude)
blood_bank$Longitude <- as.numeric(blood_bank$Longitude)

# Remove rows with missing or invalid coordinates
blood_bank <- blood_bank %>%
  filter(!is.na(Latitude), !is.na(Longitude), Latitude != 0, Longitude != 0)

# UI
ui <- fluidPage(
  titlePanel("Blood Bank Location Finder"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("state", "Select State:", choices = sort(unique(blood_bank$State))),
      selectInput("district", "Select District:", choices = NULL)
    ),
    
    mainPanel(
      leafletOutput("map")
    )
  )
)

# Server
server <- function(input, output, session) {
  
  # Update district choices based on selected state
  observeEvent(input$state, {
    districts <- blood_bank %>%
      filter(State == input$state) %>%
      pull(District) %>%
      unique() %>%
      sort()
    
    updateSelectInput(session, "district", choices = districts)
  })
  
  # Filter data based on user input
  filtered_data <- reactive({
    req(input$state, input$district)
    blood_bank %>%
      filter(State == input$state, District == input$district)
  })
  
  # Render map
  output$map <- renderLeaflet({
    data <- filtered_data()
    
    if (nrow(data) == 0) {
      return(leaflet() %>% addTiles())
    }
    
    leaflet(data) %>%
      addTiles() %>%
      addMarkers(
        lng = ~Longitude,
        lat = ~Latitude,
        popup = ~paste0(
          "<b>", Blood.Bank.Name, "</b><br>",
          "Address: ", Address, "<br>",
          "City: ", City, "<br>",
          "Contact: ", Contact.No, "<br>",
          "Mobile: ", Mobile
        )
      )
  })
}

# Run the app
shinyApp(ui = ui, server = server)
