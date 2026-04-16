#############################################
# Libraries
#############################################

library(shiny)
library(sf)
library(dplyr)
library(stringr)
library(leaflet)
library(ggplot2)
library(DT)
library(shinythemes)
library(shinycssloaders)
library(htmltools)

#############################################
# File Paths
#############################################

# Assembly Elections Paths
path_ac_2024 <- "https://github.com/hanuzalte/NCP_AP_Dashboard/main/final_election_data_mh.csv"
path_ac_2019 <- "https://github.com/hanuzalte/NCP_AP_Dashboard/main/MH%202019%20Election.csv"
path_ac_2014 <- "https://github.com/hanuzalte/NCP_AP_Dashboard/main/MH%20Election%202014.csv"
path_geo <- "https://github.com/hanuzalte/NCP_AP_Dashboard/main/india_2012-17_AC.json"
path_leaders <- "https://github.com/hanuzalte/NCP_AP_Dashboard/main/Leaders_info.csv"

# --- Local Bodies Paths ---
path_nsk_geo <- "https://github.com/hanuzalte/NCP_AP_Dashboard/main/Nasik%20Villages.geojson"
path_nsk_csv <- "https://github.com/hanuzalte/NCP_AP_Dashboard/main/Nasik%20Villages.csv"
path_pune_geo <- "https://github.com/hanuzalte/NCP_AP_Dashboard/main/521_Pune.geojson"
path_pune_csv <- "https://github.com/hanuzalte/NCP_AP_Dashboard/main/521_Pune.csv"


#############################################
# Load Election Data (2014 + 2019 + 2024)
#############################################

df_list <- list()

if(file.exists(path_ac_2014)){
  df_list[[1]] <- read.csv(path_ac_2014, stringsAsFactors = FALSE) %>%
    mutate(YEAR = "2014")
}

if(file.exists(path_ac_2019)){
  df_list[[2]] <- read.csv(path_ac_2019, stringsAsFactors = FALSE) %>%
    mutate(YEAR = "2019")
}

if(file.exists(path_ac_2024)){
  df_list[[3]] <- read.csv(path_ac_2024, stringsAsFactors = FALSE) %>%
    mutate(YEAR = "2024")
}

Maharashtra_ac <- bind_rows(df_list)

#############################################
# Load Spatial Data
#############################################

shp_data <- st_read(path_geo, quiet = TRUE)
if(file.exists(path_leaders)) maha_leaders <- read.csv(path_leaders, stringsAsFactors = FALSE)

#############################################
# Spatial Cleaning
#############################################

shp_data <- shp_data %>%
  mutate(
    AC_NAME = str_to_upper(str_trim(as.character(AC_NAME))),
    ST_NAME = str_to_upper(as.character(ST_NAME)),
    DIST_NAME = as.character(DIST_NAME),
    AC_NO = as.character(AC_NO)
  )

maha_shp <- shp_data %>%
  filter(ST_NAME == "MAHARASHTRA")

#############################################
# Election Data Cleaning
#############################################

Maharashtra_ac <- Maharashtra_ac %>%
  mutate(
    AC_NAME = str_to_upper(str_trim(as.character(AC_NAME))),
    AC_NO = as.character(AC_NO),
    PARTY = as.character(PARTY)
  )

#############################################
# Join Spatial + Election Data
#############################################

joined <- maha_shp %>%
  left_join(
    Maharashtra_ac %>%
      select(AC_NAME, AC_NO, YEAR,
             DIVISION, CANDIDATE,
             PARTY, TOTAL_VOTE, VOTE_SHARE),
    by = "AC_NAME"
  )

joined <- st_make_valid(joined)
joined$geometry <- st_simplify(joined$geometry, dTolerance = 100)

maha_data <- joined

#############################################
# --- Local Bodies Data Processing ---
#############################################

# --- Nashik Processing ---
if(file.exists(path_nsk_geo) & file.exists(path_nsk_csv)) {
  nsk_geo <- st_read(path_nsk_geo, quiet = TRUE) %>% st_make_valid()
  nsk_csv <- read.csv(path_nsk_csv)
  
  nsk_geo$VLGCD2011 <- as.character(nsk_geo$VLGCD2011)
  nsk_csv$Village.Code <- as.character(nsk_csv$Village.Code)
  
  nsk_merged <- nsk_geo %>%
    left_join(nsk_csv %>% select(-VILLNAME), by = c("VLGCD2011" = "Village.Code")) %>%
    st_transform(crs = 4326)
  
  nsk_ps <- nsk_merged %>%
    filter(!is.na(PS.Gan) & PS.Gan != "") %>%
    group_by(PS.Gan) %>%
    summarise(geometry = st_union(geometry)) %>%
    st_cast("MULTIPOLYGON") 
  
  nsk_zp <- nsk_merged %>%
    filter(!is.na(ZP.Gat) & ZP.Gat != "") %>%
    group_by(ZP.Gat) %>%
    summarise(geometry = st_union(geometry)) %>%
    st_cast("MULTIPOLYGON")
}

# --- Pune Processing ---
if(file.exists(path_pune_geo) & file.exists(path_pune_csv)) {
  pune_geo <- st_read(path_pune_geo, quiet = TRUE) %>% st_make_valid()
  pune_csv <- read.csv(path_pune_csv)
  
  pune_geo$VLGCD2011 <- as.character(pune_geo$VLGCD2011)
  pune_csv$VLGCD2011 <- as.character(pune_csv$VLGCD2011)
  
  pune_merged <- pune_geo %>%
    left_join(pune_csv %>% select(-VILLNAME), by = "VLGCD2011") %>%
    st_transform(crs = 4326)
  
  pune_ps <- pune_merged %>%
    filter(!is.na(PS_Gan) & PS_Gan != "") %>%
    group_by(PS_Gan) %>%
    summarise(geometry = st_union(geometry))
  
  pune_zp <- pune_merged %>%
    filter(!is.na(ZP_Gat) & ZP_Gat != "") %>%
    group_by(ZP_Gat) %>%
    summarise(geometry = st_union(geometry))
}

#############################################
# Party Palette
#############################################

party_colors <- c(
  "BJP" = "#FF9656",
  "INC" = "#42A5F5",
  "NCP" = "#E75480",
  "Shiv Sena" = "#C76426",
  "Shiv Sena (UBT)" = "#DDBB8A",
  "NCP(SP)" = "#00F3FF",
  "MNS" = "#FF9933",
  "VBA" = "#0000FF",
  "AIMIM" = "#006400",
  "Ind & Others" = "#BDBDBD",
  "Independent" = "#BDBDBD"
)

#############################################
# UI
#############################################

ui <- fluidPage(
  
  theme = shinytheme("flatly"),
  
  tags$div(
    style = "background:#2c3e50;padding:15px;border-radius:8px;
             text-align:center;color:white;margin-bottom:15px",
    h2("Maharashtra Election Dashboard")
  ),
  
  sidebarLayout(
    
    sidebarPanel(
      
      # --- MASTER DASHBOARD SWITCH ---
      radioButtons("view_mode", 
                   tags$strong("Select Dashboard View:"), 
                   choices = c("Assembly Elections", "Local Bodies"), 
                   selected = "Assembly Elections"),
      hr(),
      
      # --- Assembly Sidebar Elements ---
      conditionalPanel(
        condition = "input.view_mode == 'Assembly Elections'",
        
        radioButtons("year", "Election Year", 
                     choices = sort(unique(na.omit(maha_data$YEAR)), decreasing = TRUE), 
                     inline = TRUE),
        
        selectInput("division", "Division", 
                    choices = c("All", sort(unique(na.omit(maha_data$DIVISION)))), 
                    selected = "All"),
        
        selectInput("district", "District", choices = "All"),
        
        selectInput("party", "Party", choices = "All", multiple = TRUE),
        
        checkboxInput("show_labels", "Show constituency labels", FALSE)
      ),
      
      # --- Local Bodies Sidebar Elements ---
      conditionalPanel(
        condition = "input.view_mode == 'Local Bodies'",
        
        selectInput("lb_district", "Select Local Body District", 
                    choices = c("Nashik", "Pune"), selected = "Nashik"),
        hr(),
        helpText("Use the map controls (top right of the map) to toggle between ZP Gat, PS Gan, and Village boundaries.")
      )
      
    ),
    
    # --- MAIN PANEL (RIGHT SIDE) ---
    mainPanel(
      
      # --- Assembly Content ---
      conditionalPanel(
        condition = "input.view_mode == 'Assembly Elections'",
        tabsetPanel(
          tabPanel("Interactive Map", leafletOutput("map", height = 650) %>% withSpinner()),
          tabPanel("Static Map", plotOutput("ggmap", height = 650) %>% withSpinner()),
          tabPanel("Seat Counts", plotOutput("bar_seats") %>% withSpinner(), DTOutput("seat_table")),
          tabPanel("Raw Data", DTOutput("raw_table") %>% withSpinner())
        )
      ),
      
      # --- Local Bodies Content ---
      conditionalPanel(
        condition = "input.view_mode == 'Local Bodies'",
        tags$h3(textOutput("lb_title")),
        leafletOutput("local_map", height = 650) %>% withSpinner()
      )
      
    )
  )
)

#############################################
# SERVER
#############################################

server <- function(input, output, session){
  
  # --- Dynamic Title for Local Bodies ---
  output$lb_title <- renderText({
    paste(input$lb_district, "Local Bodies Map")
  })
  
  # --- Cascade Filters for Assembly Maps ---
  observeEvent(input$division, {
    df <- maha_data %>% filter(YEAR == input$year)
    if(input$division != "All"){
      df <- df %>% filter(DIVISION == input$division)
    }
    dist_choices <- sort(unique(na.omit(df$DIST_NAME)))
    updateSelectInput(session, "district", choices = c("All", dist_choices), selected = "All")
  })
  
  observeEvent(list(input$year, input$division, input$district), {
    df <- maha_data %>% filter(YEAR == input$year)
    if(input$division != "All") df <- df %>% filter(DIVISION == input$division)
    if(input$district != "All") df <- df %>% filter(DIST_NAME == input$district)
    parties <- sort(unique(na.omit(df$PARTY)))
    updateSelectInput(session, "party", choices = c("All", parties), selected = "All")
  })
  
  filtered <- reactive({
    df <- maha_data %>% filter(YEAR == input$year)
    if(input$division != "All") df <- df %>% filter(DIVISION == input$division)
    if(input$district != "All") df <- df %>% filter(DIST_NAME == input$district)
    if(!("All" %in% input$party)) df <- df %>% filter(PARTY %in% input$party)
    df
  })
  
  # --- Render Assembly Interactive Map ---
  output$map <- renderLeaflet({
    df <- filtered()
    df$color_hex <- party_colors[df$PARTY]
    df$color_hex[is.na(df$color_hex)] <- "#808080"
    
    labels <- sprintf(
      "<strong>%s</strong><br/>Winner: %s<br/>Party: %s<br/>Vote Share: %s%%",
      df$AC_NAME, coalesce(df$CANDIDATE, "N/A"), coalesce(df$PARTY, "N/A"), round(as.numeric(df$VOTE_SHARE),2)
    ) %>% lapply(htmltools::HTML)
    
    leaflet(df) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addPolygons(fillColor = ~color_hex, color = "white", weight = 1, fillOpacity = 0.7, label = labels)
  })
  
  # --- Render Static Map ---
  output$ggmap <- renderPlot({
    ggplot(filtered()) +
      geom_sf(aes(fill = PARTY), color = "white") +
      scale_fill_manual(values = party_colors, na.value = "grey80") +
      theme_void()
  })
  
  # --- Render Seat Counts ---
  output$bar_seats <- renderPlot({
    seat_df <- filtered() %>% st_set_geometry(NULL) %>% group_by(PARTY) %>% summarise(seats = n())
    ggplot(seat_df, aes(x = reorder(PARTY,-seats), y = seats, fill = PARTY)) +
      geom_col() + coord_flip() + scale_fill_manual(values = party_colors) + theme_minimal()
  })
  
  output$seat_table <- renderDT({
    datatable(filtered() %>% st_set_geometry(NULL) %>% group_by(PARTY) %>% summarise(seats = n()), options = list(pageLength = 10))
  })
  
  # --- Render Raw Data Table ---
  output$raw_table <- renderDT({
    datatable(filtered() %>% st_set_geometry(NULL), options = list(scrollX = TRUE))
  })
  
  # --- Render Local Bodies Map ---
  output$local_map <- renderLeaflet({
    req(input$lb_district)
    
    if (input$lb_district == "Nashik") {
      req(exists("nsk_merged")) # Requires Nashik data to be correctly loaded
      
      leaflet() %>%
        addProviderTiles(providers$CartoDB.Positron) %>%
        addPolygons(data = nsk_merged, fillColor = "gray", fillOpacity = 0.1, color = "white", weight = 0.5,
                    label = ~paste("Village:", VILLNAME, "| ZP Gat:", ZP.Gat, "| PS Gan:", PS.Gan),
                    labelOptions = labelOptions(direction = "auto"), group = "Villages") %>%
        addPolygons(data = nsk_ps, fill = TRUE, fillColor = "blue", fillOpacity = 0.05, color = "blue", weight = 2, dashArray = "5, 5",
                    label = ~paste("PS Gan:", PS.Gan), labelOptions = labelOptions(style = list("font-weight" = "bold"), direction = "auto"), group = "PS Gan") %>%
        addPolygons(data = nsk_zp, fill = TRUE, fillColor = "red", fillOpacity = 0.05, color = "red", weight = 3,
                    label = ~paste("ZP Gat:", ZP.Gat), labelOptions = labelOptions(style = list("font-weight" = "bold"), direction = "auto"), group = "ZP Gat") %>%
        addLayersControl(overlayGroups = c("ZP Gat", "PS Gan", "Villages"), options = layersControlOptions(collapsed = FALSE)) %>%
        hideGroup("Villages")
      
    } else if (input$lb_district == "Pune") {
      req(exists("pune_merged")) # Requires Pune data to be correctly loaded
      
      leaflet() %>%
        addProviderTiles(providers$CartoDB.Positron) %>%
        addPolygons(data = pune_merged, fillColor = "gray", fillOpacity = 0.1, color = "white", weight = 0.5,
                    label = ~paste("Village:", VILLNAME, "| ZP Gat:", ZP_Gat, "| PS Gan:", PS_Gan),
                    labelOptions = labelOptions(style = list("font-weight" = "normal", padding = "3px 8px"), textsize = "13px", direction = "auto"), group = "Villages") %>%
        addPolygons(data = pune_ps, fill = TRUE, fillColor = "blue", fillOpacity = 0.05, color = "blue", weight = 2, dashArray = "5, 5",
                    label = ~paste("PS Gan:", PS_Gan), labelOptions = labelOptions(style = list("font-weight" = "bold", "color" = "#00008B"), textsize = "15px", direction = "auto"), group = "PS Gan") %>%
        addPolygons(data = pune_zp, fill = TRUE, fillColor = "red", fillOpacity = 0.05, color = "red", weight = 3,
                    label = ~paste("ZP Gat:", ZP_Gat), labelOptions = labelOptions(style = list("font-weight" = "bold", "color" = "#8B0000"), textsize = "16px", direction = "auto"), group = "ZP Gat") %>%
        addLayersControl(overlayGroups = c("ZP Gat", "PS Gan", "Villages"), options = layersControlOptions(collapsed = FALSE)) %>%
        hideGroup("Villages")
    }
  })
}

#############################################
# Run App
#############################################

shinyApp(ui, server)