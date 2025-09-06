# To call the Required Packages
sapply(
  c("shiny", "leaflet", "ggplot2", "dplyr", "stringr", "shinythemes", "tidyr"),
  function(pkg) {
    if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
)
# Load data for city coordinates
load(file.path(getwd(), "Data", "restaurant_data", "new_city_coordinates.Rdata"))

# UI
ui <- fluidPage(
  theme = shinytheme("darkly"),  
  
  titlePanel("Exploring Restaurant Data"),
  
  tabsetPanel(
    # Main Tab Panel
    tabPanel("Explore Locations", 
             tabsetPanel(
               # Map Tab: Show map with unique cuisines in sidebar
               tabPanel("Map",
                        sidebarLayout(
                          mainPanel(
                            leafletOutput("map", width = "100%", height = "600px")
                          ),
                          sidebarPanel(
                            h4(textOutput("cuisineCaption"), style = "color: white;"),
                            tableOutput("uniqueCuisines")
                          )
                        )
               ),
               
               # Plots Tab: Sub-tabs for different types of plots
               tabPanel("Analysis",
                        tabsetPanel(
                          tabPanel("Cost Rating Distribution", 
                                   plotOutput("costRatingPlot", height = "400px")),
                          tabPanel("Cuisine Popularity", 
                                   plotOutput("cuisinePlot", height = "400px")),
                          tabPanel("Cuisine and Cost Rating Comparison", 
                                   plotOutput("priceCuisinePlot", height = "400px"))
                        )
               ),
               
               # Restaurant Filter Tab: Filter hotels by cost rating and cuisine
               tabPanel("Restaurant Filter",
                        sidebarLayout(
                          sidebarPanel(
                            selectInput("costRating", "Choose Cost Rating:",
                                        choices = c("All", "Cheap", "Moderate", "Expensive", "Very expensive"),
                                        selected = "All"),
                            selectInput("cuisine", "Choose Cuisine:",
                                        choices = c("All", "Vegetarian", "Indian", "Asian", "Italian", "Chinese","Tibetan","Middle Eastern","Lebanese","International","Japanese",
                                                    "American", "Mughlai", "Fast food", "Dessert", "Seafood", "Fusion","European","Irish","Cantonese","Healthy food",
                                                    "Pizza", "Street food", "Mexican", "African", "Grill","Wine bars","Mediterranean","Burmese","Steakhouses"),
                                        selected = "All")
                          ),
                          mainPanel(
                            tableOutput("filteredHotels")
                          )
                        )
               )
             )
    ),
    
    # Comparison Tab Panel: Compare cuisine from two different cities
    tabPanel("City Comparison",
             sidebarLayout(
               mainPanel(
                 plotOutput("comparisonPlot", height = "600px")
               ),
               sidebarPanel(
                 selectInput("comparisonCity1", "Select First City:", 
                             choices = City_Coordinates$City),
                 selectInput("comparisonCity2", "Select Second City:", 
                             choices = City_Coordinates$City)
               )
             )
    )
  )
)

# Server
server <- function(input, output, session) {
  
  # Reactively store data for the selected city
  selected_city_data <- reactiveVal(NULL)
  selected_city_name <- reactiveVal("")
  
  # Render the Leaflet map with custom markers
  output$map <- renderLeaflet({
    leaflet(City_Coordinates) %>%
      addTiles(urlTemplate = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png") %>%  # Default map layer
      addProviderTiles(providers$CartoDB.Positron) %>%  
      addCircleMarkers(
        ~Longitude, ~Latitude,
        radius = 3,  # Adjust marker size
        color = "#FFA07A",  # Coral outline
        fillColor = "#FF4500",  # Dark orange fill
        fillOpacity = 0.8,  # Semi-transparent fill
        weight = 2,  # Outline thickness
        stroke = TRUE,  # Outline enabled
        label = ~City,
        layerId = ~City,
        labelOptions = labelOptions(
          style = list(
            "color" = "white",
            "font-weight" = "bold",
            "background-color" = "rgba(44, 62, 80, 0.7)"
          ),
          textsize = "15px",
          direction = "auto",
          offset = c(5, 5)
        )
      )
  })
  
  # When a city marker is clicked, load relevant data
  observeEvent(input$map_marker_click, {
    city_name <- input$map_marker_click$id
    if (!is.null(city_name)) {
      selected_city_name(city_name)
      
      # Load specific city data file
      file_path <- paste0(file.path(getwd(), "Data", "restaurant_data", tolower(city_name), "_restaurants.Rdata"))
      if (file.exists(file_path)) {
        load(file_path)
        
        # Clean and process city data
        city_data <- city_data %>% select(-URL, -Cost_DollarSigns, -City, -State)
        city_data <- city_data %>% filter(!is.na(Cost_Text) & !is.na(Cuisine))
        
        # Extract Cost_Rating and Cost_Range
        city_data <- city_data %>%
          mutate(
            Cost_Rating = str_extract(Cost_Text, "^[^\\(]+") %>% str_trim(),
            Cost_Range = str_extract(Cost_Text, "(?<=price )[^()]+") %>% str_trim()
          ) %>%
          select(-Cost_Text)
        
        selected_city_data(city_data)
      } else {
        showNotification(paste("Data file for", city_name, "not found."), type = "error")
      }
    }
  })
  
  # Display the cuisine caption for the selected city
  output$cuisineCaption <- renderText({
    city <- selected_city_name()
    paste("Unique Cuisines in", city)
  })
  
  # Show a list of unique cuisines in the selected city
  output$uniqueCuisines <- renderTable({
    data <- selected_city_data()
    if (!is.null(data)) {
      unique_cuisines <- unique(data$Cuisine)
      data.frame(Cuisine = unique_cuisines)
    }
  })
  
  # Plot cost rating distribution
  output$costRatingPlot <- renderPlot({
    data <- selected_city_data()
    if (!is.null(data)) {
      ggplot(data, aes(x = Cost_Rating, fill = Cost_Rating)) +
        geom_bar() +
        scale_fill_brewer(palette = "Purples") +
        theme_minimal() +
        theme(
          plot.background = element_rect(fill = "#2c3e50", color = NA),
          panel.background = element_rect(fill = "#34495e", color = NA),
          axis.title = element_text(color = "white"),
          axis.text = element_text(color = "white"),
          plot.title = element_text(size = 16, face = "bold", color = "white"),
          legend.text = element_text(face = "bold", color = "white")
        ) +
        labs(title = "Distribution of Cost Ratings", x = "Cost Rating", y = "Number of Hotels")
    }
  })
  
  # Plot cuisine distribution
  output$cuisinePlot <- renderPlot({
    data <- selected_city_data()
    if (!is.null(data)) {
      barplot(table(data$Cuisine), col = "lightgreen", main = "Cuisine Popularity", xlab = "Cuisine Type", ylab = "Number of Hotels")
      grid(nx = NULL, ny = NULL, col = "gray", lty = "dotted")
    }
  })
  
  # Plot relationship between cuisine type and cost rating
  output$priceCuisinePlot <- renderPlot({
    data <- selected_city_data()
    if (!is.null(data)) {
      cost_cuisine_table <- table(data$Cuisine, data$Cost_Rating)
      barplot(cost_cuisine_table, beside = TRUE, col = rainbow(nrow(cost_cuisine_table)), 
              main = "Cuisine Variety Across Cost Ratings", xlab = "Cost Rating", ylab = "Number of Hotels",
              legend = rownames(cost_cuisine_table), args.legend = list(x = "topright", bty = "n"))
      grid(nx = NULL, ny = NULL, col = "gray", lty = "dotted")
    }
  })
  
  # Filter restaurants by selected cost rating and cuisine
  output$filteredHotels <- renderTable({
    data <- selected_city_data()
    if (!is.null(data)) {
      filtered_data <- data
      
      # Apply cost rating filter if chosen
      if (input$costRating != "All") {
        filtered_data <- subset(filtered_data, Cost_Rating == input$costRating)
      }
      
      # Apply cuisine filter if chosen
      if (input$cuisine != "All") {
        filtered_data <- subset(filtered_data, Cuisine == input$cuisine)
      }
      
      filtered_data
    }
  })
  
  # Comparison between two cities
  output$comparisonPlot <- renderPlot({
    city1 <- input$comparisonCity1
    city2 <- input$comparisonCity2
    
    # Load data for both cities
    file_path1 <- paste0(file.path(getwd(), "Data", "restaurant_data", tolower(city1), "_restaurants.Rdata"))
    file_path2 <- paste0(file.path(getwd(), "Data", "restaurant_data", tolower(city2), "_restaurants.Rdata"))
    
    if (file.exists(file_path1) & file.exists(file_path2)) {
      # Load and clean city 1 data
      load(file_path1)
      city_data1 <- city_data %>% select(-URL, -Cost_DollarSigns, -City, -State) %>% filter(!is.na(Cost_Text) & !is.na(Cuisine))
      city_data1 <- city_data1 %>%
        mutate(
          Cost_Rating = str_extract(Cost_Text, "^[^\\(]+") %>% str_trim(),
          Cost_Range = str_extract(Cost_Text, "(?<=price )[^()]+") %>% str_trim()
        ) %>% select(-Cost_Text)
      
      # Load and clean city 2 data
      load(file_path2)
      city_data2 <- city_data %>% select(-URL, -Cost_DollarSigns, -City, -State) %>% filter(!is.na(Cost_Text) & !is.na(Cuisine))
      city_data2 <- city_data2 %>%
        mutate(
          Cost_Rating = str_extract(Cost_Text, "^[^\\(]+") %>% str_trim(),
          Cost_Range = str_extract(Cost_Text, "(?<=price )[^()]+") %>% str_trim()
        ) %>% select(-Cost_Text)
      
      # Set up side-by-side plots
      par(mfrow = c(1, 2))
      
      # City 1 Cuisine Distribution
      barplot(
        table(city_data1$Cuisine),
        col = "skyblue",
        main = toupper(city1),
        xlab = "Number of Hotels",
        ylab = "Cuisine Type",
        horiz = TRUE
      )
      grid(nx = NULL, ny = NULL, col = "gray", lty = "dotted")
      
      # City 2 Cuisine Distribution
      barplot(
        table(city_data2$Cuisine),
        col = "orange",
        main = toupper(city2),
        xlab = "Number of Hotels",
        ylab = "Cuisine Type",
        horiz = TRUE
      )
      grid(nx = NULL, ny = NULL, col = "gray", lty = "dotted")
      
      # Reset plot layout
      par(mfrow = c(1, 1))
    }
  })
}

# Run the app
shinyApp(ui = ui, server = server)
