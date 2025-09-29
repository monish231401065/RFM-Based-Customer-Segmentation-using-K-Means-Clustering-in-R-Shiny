# app.R

# Load necessary libraries
library(shiny)
library(ggplot2)
library(dplyr)
library(readr)
library(factoextra)
library(DT) # For interactive data table
library(fmsb) # For the Radar Chart

# --- Setup: ABSOLUTE PATH FIX (CRITICAL) ---
# This path is confirmed from the user's input.
# The files rfm_original.csv and rfm_scaled.csv MUST be in this folder.
BASE_PATH <- "C:/Users/monis/OneDrive/Documents/Datamining Mini project/Project"

# --- UI (User Interface) ---
ui <- fluidPage(
  titlePanel("Interactive RFM Customer Segmentation (K-Means)"),
  
  sidebarLayout(
    sidebarPanel(
      # Input for selecting the number of clusters (K)
      sliderInput("k_clusters",
                  "Select Number of Clusters (K):",
                  min = 2,
                  max = 8,
                  value = 5,
                  step = 1), 
      
      # Button to trigger the analysis
      actionButton("run_clustering", "Run K-Means Analysis", class = "btn-success"),
      br(),br(),
      helpText("Change K and click 'Run Analysis' to see updated model results.")
    ),
    
    mainPanel(
      tabsetPanel(
        # Tab 1: Visualization of Cluster Separation
        tabPanel("Cluster Visualization", plotOutput("cluster_plot")),
        
        # Tab 2: Interpretation Table 
        tabPanel("Cluster Profiles & Interpretation", DT::dataTableOutput("profile_table")),
        
        # Tab 3: Radar Chart 
        tabPanel("Cluster Profile Radar Chart", plotOutput("radar_plot")) 
      )
    )
  )
)

# --- SERVER (Backend Logic) ---
server <- function(input, output) {
  
  # 1. Load RFM Data Reactively (Reads using the hardcoded absolute path)
  # The application will now reliably find the files.
  rfm_original_data <- reactive({ 
    read_csv(file.path(BASE_PATH, "rfm_original.csv")) 
  })
  
  rfm_scaled_data <- reactive({ 
    as.matrix(read_csv(file.path(BASE_PATH, "rfm_scaled.csv"))) 
  }) 
  
  # 2. Run K-Means Model (Triggers only when the 'Run Analysis' button is clicked)
  kmeans_results <- eventReactive(input$run_clustering, {
    req(input$k_clusters)
    
    # Check for file existence before running the model (Manual Check)
    if (!file.exists(file.path(BASE_PATH, "rfm_scaled.csv"))) {
      showNotification("Error: rfm_scaled.csv not found. Check BASE_PATH and file name.", type = "error")
      return(NULL)
    }
    
    set.seed(123)
    kmeans(rfm_scaled_data(), centers = input$k_clusters, nstart = 25)
  })
  
  # 3. Combined Data & Cluster Profiles
  rfm_data_with_clusters <- reactive({
    req(kmeans_results())
    req(rfm_original_data())
    
    rfm_original_data() %>%
      mutate(Cluster = as.factor(kmeans_results()$cluster))
  })
  
  cluster_profiles <- reactive({
    req(rfm_data_with_clusters())
    rfm_data_with_clusters() %>%
      group_by(Cluster) %>%
      summarise(
        Avg_Recency = round(mean(Recency), 1),
        Avg_Frequency = round(mean(Frequency), 1),
        Avg_Monetary = round(mean(Monetary), 2)
      )
  })
  
  # --- Output 1: CLUSTER VISUALIZATION ---
  output$cluster_plot <- renderPlot({
    req(kmeans_results())
    fviz_cluster(kmeans_results(), 
                 data = rfm_scaled_data(), 
                 geom = "point",
                 ellipse.type = "convex") +
      labs(title = paste("K-Means Clustering of Scaled RFM Data (K =", input$k_clusters, ")"),
           subtitle = "Separation displayed on first two principal components (Dim1 and Dim2).")
  })
  
  # --- Output 2: CLUSTER PROFILE TABLE ---
  output$profile_table <- DT::renderDataTable({
    req(cluster_profiles())
    
    profile <- rfm_data_with_clusters() %>%
      group_by(Cluster) %>%
      summarise(N_Customers = n()) %>%
      left_join(cluster_profiles(), by = "Cluster") %>%
      mutate(
        Percent_of_Total = round(N_Customers / sum(N_Customers) * 100, 1),
        
        Interpretation = case_when(
          Avg_Recency < 50 & Avg_Frequency > 10 & Avg_Monetary > 5000 ~ "Champions (Top Value)",
          Avg_Recency < 50 ~ "New/Active Customers",
          Avg_Recency > 150 & Avg_Monetary < 500 ~ "At-Risk/Losing",
          TRUE ~ "Loyal/Mid-Value"
        )
      )
    
    DT::datatable(profile, options = list(pageLength = 8))
  }, server = FALSE) 
  
  # --- Output 3: RADAR CHART ---
  output$radar_plot <- renderPlot({
    req(cluster_profiles())
    
    radar_data_raw <- cluster_profiles() %>% select(Avg_Recency, Avg_Frequency, Avg_Monetary)
    
    # Normalize (0 to 1) for the radar chart visualization
    normalize <- function(x) { (x - min(x)) / (max(x) - min(x)) }
    radar_data_norm <- as.data.frame(lapply(radar_data_raw, normalize))
    
    # Invert Recency so 'higher' on the axis means 'better' (more recent)
    radar_data_norm$Avg_Recency <- 1 - radar_data_norm$Avg_Recency
    
    # Add max/min rows (required by fmsb::radarchart)
    max_min <- data.frame(Avg_Recency = c(1, 0), Avg_Frequency = c(1, 0), Avg_Monetary = c(1, 0))
    
    # Combine max/min with normalized data
    radar_data <- rbind(max_min, radar_data_norm)
    rownames(radar_data) <- c("Max", "Min", paste("Cluster", cluster_profiles()$Cluster))
    
    # Generate the Radar Chart
    fmsb::radarchart(
      radar_data,
      seg = 4, 
      plty = 1, 
      plwd = 2, 
      pcol = 1:nrow(cluster_profiles()), 
      vlabels = c("Recency (Inverted)", "Frequency", "Monetary"),
      title = "Normalized Cluster Profiles (0=Worst, 1=Best)"
    )
    
    # Add legend 
    legend("bottomright", legend = rownames(radar_data)[-c(1,2)], col = 1:nrow(cluster_profiles()), lty = 1, lwd = 2, cex = 1.0)
  }, height = 550, width = 650)
  
} 

# --- FINAL LINE: Runs the Shiny Application ---
shinyApp(ui, server)