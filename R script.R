# Install once (if not installed yet)
install.packages("readxl")

# Load package
library(readxl)

# Read the Excel file
retail <- read_excel("C:/Users/monis/Downloads/Online Retail.xlsx")

# Preview first few rows
head(retail)
str(retail)
---------------------------------------------------------------------------
  library(ggplot2)
library(dplyr)

# Clean basic: remove NA CustomerID
retail_clean <- retail %>% filter(!is.na(CustomerID))

# Total sales per country
retail_clean %>%
  group_by(Country) %>%
  summarise(TotalSales = sum(Quantity * UnitPrice, na.rm = TRUE)) %>%
  arrange(desc(TotalSales)) %>%
  ggplot(aes(x = reorder(Country, TotalSales), y = TotalSales)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Total Sales by Country", x = "Country", y = "Sales (£)")
----------------------------------------------------------------------------------
  #Step 2: Data Cleaning
  library(dplyr)

# Remove missing CustomerID rows (anonymous purchases not useful for analysis)
retail_clean <- retail %>%
  filter(!is.na(CustomerID))

# Remove cancelled invoices (InvoiceNo starting with 'C')
retail_clean <- retail_clean %>%
  filter(!grepl("^C", InvoiceNo))

# Remove rows with negative/zero Quantity or UnitPrice
retail_clean <- retail_clean %>%
  filter(Quantity > 0, UnitPrice > 0)

# Create a new column: Total Sales Value
retail_clean <- retail_clean %>%
  mutate(Sales = Quantity * UnitPrice)

# Check cleaned dataset
summary(retail_clean)

#Step 3: Exploratory Data Analysis (EDA)
--------------------------------------------------------------------------
  #1. Top 10 Products by Sales
  top_products <- retail_clean %>%
  group_by(Description) %>%
  summarise(TotalSales = sum(Sales, na.rm = TRUE)) %>%
  arrange(desc(TotalSales)) %>%
  slice_head(n = 10)

ggplot(top_products, aes(x = reorder(Description, TotalSales), y = TotalSales)) +
  geom_col(fill = "darkgreen") +
  coord_flip() +
  labs(title = "Top 10 Products by Sales", x = "Product", y = "Sales (£)")
#2. Sales by Country
top_countries <- retail_clean %>%
  group_by(Country) %>%
  summarise(TotalSales = sum(Sales, na.rm = TRUE)) %>%
  arrange(desc(TotalSales))

ggplot(top_countries, aes(x = reorder(Country, TotalSales), y = TotalSales)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Sales by Country", x = "Country", y = "Sales (£)")

#3. Monthly Sales Trend
library(lubridate)

retail_clean <- retail_clean %>%
  mutate(InvoiceDate = as.POSIXct(InvoiceDate, format = "%Y-%m-%d %H:%M:%S"),
         Month = floor_date(InvoiceDate, "month"))

monthly_sales <- retail_clean %>%
  group_by(Month) %>%
  summarise(TotalSales = sum(Sales, na.rm = TRUE))

ggplot(monthly_sales, aes(x = Month, y = TotalSales)) +
  geom_line(color = "purple", size = 1) +
  geom_point(color = "red") +
  labs(title = "Monthly Sales Trend", x = "Month", y = "Sales (£)")
-----------------------------------------------------------------------------------
  #Step 4: RFM Feature Engineering in R
  
  # Load lubridate for date functions
  library(lubridate)
library(dplyr)

# Convert InvoiceDate to a proper Date object (if not already done)

retail_clean <- retail_clean %>%
  mutate(InvoiceDate = as.Date(InvoiceDate))

# 1. Determine the latest transaction date and set the reference date
latest_date <- max(retail_clean$InvoiceDate)
reference_date <- latest_date + 1

# 2. Calculate the RFM values for each unique CustomerID
rfm_df <- retail_clean %>%
  group_by(CustomerID) %>%
  summarise(
    # Recency: Days since last purchase (The smaller the number, the more recent)
    Recency = as.numeric(reference_date - max(InvoiceDate)),
    
    # Frequency: Total number of unique invoices (transactions)
    Frequency = n_distinct(InvoiceNo),
    
    # Monetary: Total Sales amount
    Monetary = sum(Sales, na.rm = TRUE)
  )

# Display summary of the calculated RFM values
print("Summary of RFM Data:")
summary(rfm_df)
head(rfm_df)
-------------------------------------------------------------------------------
  
  -------------------------------------------------------------------------------
  #Step 5: Preprocessing for K-Means Clustering
  # Remove CustomerID for clustering and store only the RFM values
  rfm_data <- rfm_df %>%
  select(Recency, Frequency, Monetary)

# Handle outliers using Log Transformation (common practice for highly skewed RFM data)
# Add a small constant to avoid log(0)
rfm_data_log <- rfm_data %>%
  mutate(
    Recency = log(Recency + 0.01),
    Frequency = log(Frequency),
    Monetary = log(Monetary + 0.01) # Monetary often has zero values
  )

# Standardize the log-transformed data (Z-score normalization)
rfm_scaled <- scale(rfm_data_log)

# Check the scaled data
print("Summary of Scaled RFM Data:")
summary(rfm_scaled)
------------------------------------------------------------------------------------
  #Step 6: Determining Optimal K for K-Means (The EDA for Clustering)
  # Install and load the factoextra package for clustering visualization
  # install.packages("factoextra")
  library(factoextra)

# Run the K-Means algorithm for 1 to 10 clusters
set.seed(123) # for reproducibility
fviz_nbclust(rfm_scaled,
             kmeans,
             method = "wss") +
  labs(title = "Elbow Method to Determine Optimal K")

# Based on the plot, select an appropriate K (usually 3, 4, or 5).
# For this project, let's proceed assuming K=4 is a good choice.
optimal_k <- 4
----------------------------------------------------------------------------------------
  #step:7:K-Means Model Building and Assigning Labels
  
  # Load the cluster package (if not loaded)
  # install.packages("cluster")
  library(cluster)
library(dplyr)

# 1. Run K-Means with the chosen optimal_k (assuming K=4 for demonstration)
set.seed(123) # Set seed for reproducible results
optimal_k <- 4
kmeans_model <- kmeans(rfm_scaled, centers = optimal_k, nstart = 25)

# 2. Add the cluster assignments back to the original (non-scaled) RFM dataframe
rfm_final <- rfm_df %>%
  mutate(Cluster = kmeans_model$cluster)

# Convert Cluster to a factor for better visualization and grouping
rfm_final$Cluster <- as.factor(rfm_final$Cluster)

# Preview the final dataframe with cluster labels
head(rfm_final)
-------------------------------------------------------------------------
  Step 8: Interpretation and Profiling (The Key Data Mining Step)
# Calculate the mean RFM values for each cluster
cluster_profiles <- rfm_final %>%
  group_by(Cluster) %>%
  summarise(
    N_Customers = n(),
    Avg_Recency = round(mean(Recency), 1),
    Avg_Frequency = round(mean(Frequency), 1),
    Avg_Monetary = round(mean(Monetary), 2)
  ) %>%
  # Calculate the percentage size of each cluster
  mutate(
    Percent_of_Total = round(N_Customers / sum(N_Customers) * 100, 1)
  )

# Display the cluster profiles to interpret the segments
print("Cluster Profiles (Mean RFM Values):")
print(cluster_profiles)

# Use the table above to manually assign segment names:
# Example Interpretation (You will fill these based on your results!):
# - Cluster with Low Recency, High Frequency, High Monetary: Champions
# - Cluster with High Recency, Low Frequency, Low Monetary: At-Risk/Losing
# - Cluster with Low Recency, Low Frequency, Low Monetary: New Customers
# - Cluster with Mid Recency, High Frequency, Mid Monetary: Loyal Customers
-----------------------------------------------------------------------------------
  #Step 9: Visualization (EDA for Presentation)
  # Load factoextra for visualization
  install.packages("fmsb")
library(factoextra)

# 1. Visualize the clusters on a 2D plot (e.g., Monetary vs. Frequency)
# Since you scaled the data, we use the scaled data for the plot.
fviz_cluster(kmeans_model,
             data = rfm_scaled,
             geom = "point",
             ellipse.type = "convex") +
  labs(title = "K-Means Clustering of Customers (Scaled RFM)")

# 2. Visualize the RFM variable means using a radar chart (excellent for profiling)
# Note: This requires transposing the cluster_profiles data or using a specialized package
# install.packages("fmsb")
library(fmsb)

# You will need to prepare a proper data frame for the radarchart based on your cluster_profiles.
# For the report, the 'cluster_profiles' table itself is the primary evidence.

# Load ggplot2 (if not already loaded)
library(ggplot2)

# Use the cluster_profiles table created in Step 8
# (Assuming you saved the cluster profiles table from the previous step)
# Example data structure needed for the plot (re-run Step 8 if needed):
# cluster_profiles <- rfm_final %>% group_by(Cluster) %>% summarise(N_Customers = n(), ...)

ggplot(cluster_profiles, aes(x = "", y = N_Customers, fill = Cluster)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +
  geom_text(aes(label = paste0(Percent_of_Total, "%")), 
            position = position_stack(vjust = 0.5)) +
  labs(title = "Customer Distribution Across RFM Segments", fill = "Cluster ID") +
  theme_void() # Minimal theme for a pie chart


#2. Visualizing Cluster Separation (Scatter Plot)

# Visualize the clusters using two key RFM variables
ggplot(rfm_final, aes(x = Monetary, y = Frequency, color = Cluster)) +
  geom_point(alpha = 0.6) +
  labs(title = "Customer Segments: Monetary vs. Frequency",
       x = "Total Monetary Value (£)",
       y = "Transaction Frequency") +
  theme_minimal()