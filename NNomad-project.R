# A)Dataset preparation and description +
#1---------------------------------------------------------------------------------------------------------------------------------------
#1
#Loading the necessary library for web scraping and HTML parsing:
install.packages("rvest")
library(rvest)
#---------------------------------------------------------------------------------------------------------------------------------------
#2 Defining the URL to scrape data from.

#We selected Numbeo because it uses standardized index values. 
#This allows for comparison within a specific scale (0-100+).
#It avoids currency conversion issues and makes comparing diverse economies more efficient.
url_main="https://www.numbeo.com/quality-of-life/rankings.jsp?title=2025-mid"

#---------------------------------------------------------------------------------------------------------------------------------------
#3
#Parsing the URL into HTML format to store it in R's memory.
page_main= read_html(url_main)

#---------------------------------------------------------------------------------------------------------------------------------------
#4
#Extracting the main table from the HTML structure.
#We select the specific node (table with id 't2') using html_node.
#Then we convert the HTML table into a valid R data frame.
first_table = html_node(page_main,"table#t2")
main_data= html_table(first_table)
head(main_data)
sum(is.na(main_data))
View(main_data)

#---------------------------------------------------------------------------------------------
#6
#Web scraping is complete. 
#Now, we select specific columns from the raw table to serve as attributes for Machine Learning.
#We select columns 2, 4, 5, 6, and 7 from 'main_data'.
#We standardize the column names for clarity and ease of use.
clean_main_data= main_data[,c(2,4,5,6,7)]
View(clean_main_data)
colnames(clean_main_data) = c("City", "Purchasing_Power", "Safety", "Health","Living_cost" )

#----------------------------------------------------------------------------------------------------------------------------------------
#8
#Checking data types and ensuring no currency symbols or string characters interfere.
#Clustering algorithms require numeric inputs and do not accept NULL values.

str(clean_main_data)
sum(is.na(clean_main_data))
write.csv2(clean_main_data, "digital_nomad_clustering.csv", row.names=FALSE)
write.csv2(main_data, "nomad_clustering.csv", row.names=FALSE)
#--------------------------------------------------------------------------------------------------------
#B)Descriptive Data Analysis
#1
#Numbeo is a crowdsourced database.
#It collects standardized surveys from users in different cities.
#Answers are weighted, normalized, and converted into comparative indices.
#------------------------------------------------------------------------------------------------
#2
#Understanding the dataset attributes:
View(clean_main_data)
#Note:Numbeo provides perception and experience-based comparative data, not official gov statistics.

#Purchasing_Power: Measures how many goods/services an average salary can buy. 
#(e.g., If the base city is NY=100, a score of 120 means 20% higher purchasing power).

#Safety: Perception of safety by citizens (risk of crime, walking alone, etc.).

#Health: Perceived quality of the healthcare system (speed, access to doctors, equipment).

#Living_cost: Prices of consumer goods (groceries, restaurants, transportation).

#Traffic commute: Perception of traffic density and time lost in daily commute.

#Pollution index: Perception of air/water quality and cleanliness.

#Climate index: The perceived quality of the climate for livability.
#-------------------------------------------------------------------------------------------------------
#3
#Interpretations of Summary Statistics
#Since the dataset is fully numeric, we perform statistical analysis.
#Separating numeric data for summary:
statistic_dataset= clean_main_data[-c(1)]
View(summary(statistic_dataset))
summary(statistic_dataset)
#Insights:
#Purchasing Power: Huge gap between min (10.9) and max (200.8). This indicates massive wealth disparity between cities.
#Health > Safety: Global health averages are higher than safety scores. Accessing a doctor is generally easier than avoiding crime globally. Even the lowest health score is better than the lowest safety score.
#Cost of Living: Average is 52 (half of the max), suggesting that many cities worldwide are actually affordable.
#------------------------------------------------------------------------------------------------------------------------------------
#4
#Spread Analysis: Examining how data is distributed around the mean.
#We calculate the CV (Coefficient of Variation) percentage to see the rate of change across cities.
#This helps us understand if there is a global standard or if geography significantly dictates quality of life.
std_deviations = sapply(statistic_dataset, sd)
means = sapply(statistic_dataset, mean)
cv_percentage = (std_deviations / means) * 100
spread_table = data.frame(
  Mean = round(means, 2),
  Standard_Deviation = round(std_deviations, 2),
  CV_Percentage = round(cv_percentage, 2)
)
print("Spread Analysis Table:")
print(spread_table)
View(spread_table)
#Interpretations of Spread Table:
#Health (12%): Lowest variation. Indicates that a general standard of healthcare exists across most analyzed cities.
#Purchasing Power (40%): Highest variation. Confirms massive economic differences; some cities are very rich while others are very poor.
#Living Cost: Significant range (17 to 100+), showing distinct tiers of affordability.
#----------------------------------------------------------------------------------------------------------------------------------------------------------------
#Correlation Analysis
#Range: -1 to +1. (0 = No relation, +1 = Perfect positive, -1 = Perfect negative).
View(cor(statistic_dataset))
install.packages("corrplot")
library("corrplot")
cor_matrix_check = cor(statistic_dataset)
corrplot(cor_matrix_check, method= "number", type="upper", tl.col="black",)
#Correlation Insights:
#Purch_Power vs. Living_Cost (0.72): Strong positive correlation. High income generally correlates with high cost of living.
#Health: Moderate positive correlation with Wealth/Cost. Better healthcare is often found in developed, expensive cities.
#Safety: Very weak correlation with Purchasing Power or Cost. 
#The low correlation for Safety means it is possible to find cities that are both CHEAP and SAFE.



# --- C. Data Visualization: Distribution and Mean Analysis ---
#In this section, we want to see how the scores are distributed.
#We will look at the average scores and how much the cities differ from each other.
library(ggplot2)

#1.Preparing the Data 
#ggplot library works better with "long format" data.
#Our current data is in "wide format" (columns are side by side).
#We use the stack() function to put all scores in one column.
#This does not change our main dataset, we just create a temporary one for the plot.
visual_data <- stack(statistic_dataset)
colnames(visual_data) <- c("Score", "Metric") #Renaming columns to be clear

# 2. Creating the Plot
# We are adding layers to the plot one by one.
ggplot(visual_data, aes(x = Metric, y = Score , color = Metric)) +
  
  #A.Showing All Cities 
  #We use geom_jitter instead of geom_point.
  #This adds a small random space between dots so they don't overlap.
  #This way, we can see where the cities are concentrated.
  geom_jitter(width = 0.2, alpha = 0.5, size = 1.5) +
  
  #B.Showing the Average(Mean)
  #We add a big red diamond to show the average score of each category.
  stat_summary(fun = mean, geom = "point", shape = 18, size = 5, color = "red") +
  
  #C.Showing the Standard Deviation (Variation)
  #These bars show the standard deviation.
  #If the bar is long, it means cities are very different from each other in that category.
  #If the bar is short, cities are similar to the average.
  stat_summary(fun.data = mean_sdl, fun.args = list(mult = 1), 
               geom = "errorbar", width = 0.2, color = "black", size = 0.8) +
  
  #D.Visual Settings
  theme_minimal() + # Making the background clean
  labs(title = "Distribution of Scores & Averages",
       subtitle = "Dots: Cities | Red Diamond: Average | Black Lines: Standard Deviation",
       y = "Score / Index",
       x = "Categories") +
  
  theme(legend.position = "none")


# D) DATA PRE-PROCESSING-----------------------------------------------------
# This section focuses on preparing the dataset for clustering analysis.
# several preprocessing steps are applied to ensure reliable and interpretable results.

# 1- Required Libraries
# The following libraries are used for clustering analysis and visualization.
# factoextra provides functions for cluster visualization 
# gridExtra is used for arranging multiple plots.
install.packages("factoextra")
install.packages("gridExtra")
library(factoextra)
library(gridExtra)

# 2- creating a separate dataset for Clustering protect the integrity of the original dataset, a  copy is created
# specifically for clustering-related operations.

df_clustring <- as.data.frame(clean_main_data) 

# 3- Assigning City Names as Row Names
# clustering algorithms require numerical input. the city variable is removed
# but to maintain interpretability, city names are assigned as row names.

rownames(df_clustring) <- df_clustring$City

# 4- Removing Non Numerical Variables
# After assigning city names as row identifiers the character type column is removed from the dataset

df_clustering <- df_clustring[, -1]
head(df_clustering)

# 5- Feature Scaling since variables are measured on different scales
# standardization is applied to prevent any single variable from dominating the clustering results.

df_scaled <- scale(df_clustering)
summary(df_scaled)



# E) DETERMINING THE OPTIMAL NUMBER OF CLUSTERS---------------------------------------------------------------
# In this section, different methods are used to determine the most appropriate number of clusters for the dataset.
# Both the Elbow method and hierarchical clustering (Ward method) are used to support a better decision.

# 1- Elbow Method----------------------------
# The Elbow method evaluates the within cluster sum of squares across different values of k.
# The optimal number of clusters is identified at the point where marginal improvements begins
fviz_nbclust(df_scaled, kmeans, method = "wss", k.max = 10) +
  labs(subtitle = "Elbow Method")

# 2- Ward's Method---------------------------------------
# Ward’s method builds a hierarchical structure based on wuclidean distance and aims to minimize variance.
# The resulting dendrogram provides additional insight into the natural grouping of the data.

dist_matrix <- dist(df_scaled, method = "euclidean")
hc_model <- hclust(dist_matrix, method = "ward.D2")


# Based on the combined interpretation of the Elbow plot and the hierarchical clustering dendrogram,
# k = 4 is selected as the optimal number of clusters.

fviz_dend(hc_model,
          k= 4,
          cex=0.6,
          k.colors= "jco",
          rect= TRUE, 
          rect_border = "jco",
          rect_fill = TRUE,
          main = "Cluster Dendrogram"
          )


#--------------------------------------------------------------------------------------------------------------------
# F) CLUSTERING APPLICATION
# In this section the K-Means clustering algorithm is applied using the previously determined number of clusters.

# 1- Running the K-Means Algorithm-----------------------------------
# The algorithm is initialized multiple times (nstart) to reduce sensitivity to first centroid tried
# A fixed seed is used to ensure reproducibility.
set.seed(123)   
kmeans_final <- kmeans(df_scaled, centers = 4, nstart = 25)


# 2- Visualization of Cluster Structure
# The resulting clusters are visualized in a two-dimensional space to examine cluster separation and overall structure.

fviz_cluster(kmeans_final, data= df_scaled,
             geom = "point", #for a view with just dots, because names gives chaos
             palette= "jco", #clour palette
             ellipse.type = "convex",  #drawing of the clusters
             repel= TRUE,  
             ggtheme = theme_minimal(),
             main= "Model: City Grouping")

#-----------------------------------------------------------------------------------------------------------------------------
# G) CLUSTER PROFILING
# This section aims to define the characteristics of each cluster. Cluster profiling is performed by calculating
# the average values of key indicators within each cluster.

# 1- Adding Cluster Labels to the Main Dataset 
clean_main_data$Cluster <- as.factor(kmeans_final$cluster)

# 2- Calculating Cluster-Level Averages 
# Mean values are computed for each variable within clusters to identify socio-economic and quality-of-life patterns.

cluster_summary <- aggregate(clean_main_data[, 2:5],
                             by = list(Cluster_No = clean_main_data$Cluster),
                             FUN = mean)

#rounding numbers for better understanding
cluster_summary[, 2:5] <- round(cluster_summary[, 2:5], 2)

#printing the results
print("GRUP ORTALAMALARI")
print(cluster_summary)

# Since cluster labels produced by K-Means are arbitrary, clusters are reordered and relabeled based on their overall profiles.
# This step improves interpretability and makes easy for comparison.

clean_main_data$Cluster_Label <- factor(clean_main_data$Cluster,
                                        levels = c(1,3,4,2),
                                        labels = c("Elite Cities",
                                                   "Sweet Spots",
                                                   "Paradox Cities",
                                                   "Survival Cities"))

#the previous cluster column that shows wrong cluster numbering is set to null since its not needed anymore
clean_main_data$Cluster <- NULL

#creating final table
final_table <- aggregate(clean_main_data[, 2:5],
                         by= list(Category= clean_main_data$Cluster_Label),
                         FUN = mean)
# To provide a better comparison, we calculate the global average of all cities and add it to the final summary table.
global_means <- colMeans(clean_main_data[, 2:5], na.rm = TRUE)
general_avg_row <- data.frame(Category = "General Average", 
                              t(global_means))
general_avg_row[, 2:5] <- round(general_avg_row[, 2:5], 2)
final_table <- rbind(final_table, general_avg_row)


final_table[, 2:5] <- round(final_table[, 2:5], 2)
View(final_table)
print(final_table)

#Analysis and interpretation of the resulting clusters:
#cluster-1: Elite Cities: Cities with highest purchasing power and safety, health scores like Zurich or The Hague.
#Ideal for high-income nomads prioritizing comfort and top-tier infrastructure, but they are expensive.
#cluster-2: Sweet Spots: This cluster is the best option for value seeker nomads.
#it has a normal purchasing power even though there is a really good safety and health score and they are also cheap.
#The safety and health scores are high, living cost is moderate/low and they offer the best ROI compared to other clusters.
#cluster-3: Paradox Cities: This cluster includes cities that are expensive but don't offer proportional safety or economic benefits.
#they has a better purchising power even then elite cities but safety score is way lower than avarage.
#mainly includes metropoles that have many suburbs in it like american mega cities
#low ROI for nomads; high cost of living without the "Elite" advantages.
#cluster-4: Survival Cities: This cluster includes cities with the lowest safety and purchasing power scores.
#Not ideal for nomad life and not livable due to high stress and infrastructural challenges.

#how many cities in a cluster
print("Distrubtion of the Groups")
print(table(clean_main_data$Cluster_Label))

#saving the data as excel format
write.csv(clean_main_data, "Base_Model_Final_Profiled.csv", row.names = FALSE)

#--------------------------------------------------------------------------------------------------------------------
# H- SCENARIO COMPARISON: DATA PREPARATION
# ın this section, we aim to test three different scenarios to identify the most suitable clustering structure.
# ınstead of using all variables at once, we introduce "Traffic", "Pollution", and "Climate" variables individually to the Base Model
# this allows us to observe which scenario will be best for clustering and k number  and also the specific impact of each environmental factor on city groupings.
# we will see the specific impact of each environmental factor on city groupings.

#1. defining the scenorios---------------------------

# scenario 1: Base Model + Traffic Time
# rhe hypothesis about clustering an analyse is commute time significantly affects the quality of life for digital nomads.
# we will select columns in this scenario: City(2), Purchasing(4), Safety(5), Health(6), LivingCost(7), Traffic(9)

scenario1_raw <- main_data[, c(2,4,5,6,7,9)]
colnames(scenario1_raw) <- c("City", "Purchasing_Power", "Safety", "Health", "Living_Cost", "Traffic_Time")

#scenario 2 : Base Model + Pollution--------------------------------------
#in this scenario the hypothesis is environmental pollution is a key negative factor distinguishing developed cities.
# we will be selecting columns: City(2), Purchasing(4), Safety(5), Health(6), LivingCost(7), Pollution(10)
scenario2_raw <- main_data[, c(2,4,5,6,7,10)]
colnames(scenario1_raw) <- c("City", "Purchasing_Power", "Safety", "Health", "Living_Cost", "Pollution")

# scenario 3: Base Model + Climate
# in this scenario the hypothesis is conditions might be a polarizing factor based on the nomads preference
# wwe will be selecting columns: City(2), Purchasing(4), Safety(5), Health(6), LivingCost(7), Climate(11)
scenario3_raw <- main_data[, c(2,4,5,6,7,11)]
colnames(scenario3_raw) <- c("City", "Purchasing_Power", "Safety", "Health", "Living_Cost", "Climate")

# 2. Data Cleaning and Scaling Function ------------------------------------------------------
# to ensure consistency across all scenarios, we define a function for preprocessing.
# this function performs two critical steps:
# -removes missing values
# sets city names as row indices for clustering
# scales the data so that all variables contribute equally

prepare_data <- function(df_input) {
  df_clean <- na.omit(df_input)         #remove rows with missing values
  df_clean <- as.data.frame(df_clean)   #convert tibble to standard data frame to allow row names
  rownames(df_clean) <- df_clean$City   #assign City names to row names
  df_numeric <- df_clean[, -1]          #remove the "City" column
  df_scaled <- scale(df_numeric)        #apply standardization
  
  return(df_scaled) }

# 3. Applying the Function to Create Scaled Datasets -----------------------------------------
data_s1_scaled <- prepare_data(scenario1_raw)
data_s2_scaled <- prepare_data(scenario2_raw)
data_s3_scaled <- prepare_data(scenario3_raw)


#-----------------------------------------------------------------------------------------------------------------------------
# I-DETERMINING OPTIMAL CLUSTER COUNT (ELBOW & WARD METHODS)------------------------------------------
# in this section, we analyze each scenario to determine the optimal number of clusters (k)
# we will be using two methods for validation: elbow and ward method


#scenario 1: BASE MODEL + TRAFFIC---------------------

#1-Elbow Method 
# The plot shows the Sum of Square against the number of clusters.
p1_elbow <- fviz_nbclust(data_s1_scaled, kmeans, method = "wss")+
  labs(title = "Scenario 1 (Traffic) - Elbow Method")

# 2-Ward's Method
dist_s1 <- dist(data_s1_scaled, method = "euclidean")
hc_s1 <- hclust(dist_s1, method = "ward.D2")

p1_ward <- fviz_dend(hc_s1, 
                     k=3,
                     cex= 0.6,
                     k_colors = "jco",
                     rect= TRUE,
                     rect_fill = TRUE,
                     main= "Scenario 1",
                     )
# scenario 2: BASE MODEL + POLLUTION ---------------------------

#1-Elbow Method 
# The plot shows the Sum of Square against the number of clusters.
p2_elbow <- fviz_nbclust(data_s2_scaled, kmeans, method = "wss")+
  labs(title = "Scenario 2 (Pollution) - Elbow Method")


# 2-Ward's Method
dist_s2 <- dist(data_s2_scaled, method = "euclidean")
hc_s2 <- hclust(dist_s2, method = "ward.D2")

p2_ward <- fviz_dend(hc_s2, 
                     k=3,
                     cex= 0.6,
                     k_colors = "jco",
                     rect= TRUE,
                     rect_fill = TRUE,
                     main= "Scenario 2",)

#scenario 3: BASE MODEL + CLIMATE----------------------

#elbow method
p3_elbow <- fviz_nbclust(data_s3_scaled, kmeans, method = "wss")+
  labs(title = "Scenario 3 (Climate) - Elbow Method")

#wards method
dist_s3 <- dist(data_s3_scaled, method = "euclidean")
hc_s3 <- hclust(dist_s3, method = "ward.D2")

p3_ward <- fviz_dend(hc_s3, 
                     k=3,
                     cex= 0.6,
                     k_colors = "jco",
                     rect= TRUE,
                     rect_fill = TRUE,
                     main= "Scenario 3",)


#DISPLAYING RESULTS -------------------------
# Printing plots side by side to see and analyse
grid.arrange(p1_elbow, p1_ward, nrow = 2)
grid.arrange(p2_elbow, p2_ward, nrow = 2)
grid.arrange(p3_elbow, p3_ward, nrow = 2)


#after the analysis based on the two method we applied we have seen that scenario 3 is the best option in terms of the most prominent k value
#in the scenario 3 there is a clear k=3 situation. Both in elbow (which has a breakdown point) and ward method(which is clearly away from bottom line)
#but in terms of the clustering strategy, we need to choose scenario 2
#because Climate(scenario 3) is clearly a personal data and has a very low correlation and relationship with other base columns
#some cities may be clearly livable, cheap and safe but because it is in a for example sweden and cold it could be in a bad cluster and its not ideal
#but pollution is have a good corraltion with other base columns because a city with a good socio-economic place will not be polluted
#and there is not a significant difference in terms of clarity of k selection
#we didnt choose traffic also because its not good in terms of k clarity of k, and nearly every metropol has traffic and its not so important matter for our nomads

#--------------------------------------------------------------------------------------------------------------------
#J- FINAL CLUSTERING EXECUTION-----------------------------------------------
#the Elbow method and Dendrogram visual inspection suggest that k=3 provides
# the optimal balance between segmentation detail and cluster stability


#1- running K-means ------------------------------
# we will apply the K-Means algorithm with the chosen parameters.

set.seed(123)
kmeans_alternative <- kmeans(data_s2_scaled, 
                       centers = 3,
                       nstart = 25)
#2- visualization of the final alternative clustes scenario-----------------------------------------------
# a 2D visualization of the 3 clusters
# this plot visually confirms how well-separated the groups are.

fviz_cluster(kmeans_alternative, data= data_s2_scaled,
             geom = "point",
             palette = "jco",             # Color palette 
             ellipse.type = "convex",     # Draws around each cluster
             repel = TRUE,                # Avoids text overlapping for city names
             ggtheme = theme_minimal(),
             main= "Scenario 2 (Base + Pollution) - 3 Clusters")

#3- cluster Profiling ------------------------------------------------------
# to understand the personality of each cluster, we calculate the average values of original variables.

alternative_df <- na.omit(scenario2_raw)
alternative_df$Cluster <- as.factor(kmeans_alternative$cluster)
#adding the assigned Cluster ID to the raw dataset 
alternative_df$Cluster <- as.factor(kmeans_alternative$cluster)

#calculating the mean of each variable
cluster_means <- aggregate(alternative_df[, 2:6], 
                           by = list(Cluster_ID = alternative_df$Cluster), 
                           FUN = mean)
#rounding the numbers for better readability
cluster_means[, 2:6] <- round(cluster_means[, 2:6], 2)

#adding the count of cities in each cluster to see distribution
city_counts <- table(alternative_df$Cluster)

cluster_means$`Purchasing Power Index.1` = NULL

#displaying the results

View(cluster_means)
print(city_counts)
View(alternative_df)



write.csv(alternative_df, "Alternative_Clustered_Cities_S2.csv", row.names = FALSE)

#--------------------------------------------------------------------------------------------------------------------
# k- ALTERNATIVE SCENARIO LABELING

#based on the analysis that we have on the our alternative scenario's clusters:
#cluster-1: Elite eco havens: Cities with highest purchasing power and lowest pollution, like netherlands or sweden cities
#cluster-2: Safe and Balanced hubs: THıs cluster is the best option for our nomads: 
#the purchasing power is modarate, living cost is low, pollution is low and they are also safer than other two cluster.
#cluster-3: Stressed Metropoles/Cities: This cluster is include both stressed metropoles(like istanbul) and undeveloped cities (like karachi, pakistan)
#not ideal for nomad life and not livable. 

#1- assigning descriptive labels ---------------------------------------
# we convert the cluster column that we have created into a factor variable with ordered levels.

alternative_df$Cluster_Label <- factor(alternative_df$Cluster,
                                       levels = c(2,3,1),  # mapping based on the analysis
                                       labels = c("Elite eco Havens",
                                                  "Safe and Balanced Hubs",
                                                  "Stressed Metropolises/Cities"))

# the original numeric cluster column is no longer needed as the descriptive labels:
alternative_df$Cluster <- NULL


#2- alternative scenario final summary-----------------------------------------------
#generating the final result for our alternative scenario and its table

alternative_summary <- aggregate(alternative_df[, 2:6], 
                           by = list(Category = alternative_df$Cluster_Label), 
                           FUN = mean)

alternative_summary[, 2:6] <- round(alternative_summary[, 2:6], 2)

# ADDING GENERAL AVERAGE TO ALTERNATIVE SCENARIO TABLE
global_means_alt <- colMeans(alternative_df[, 2:6], na.rm = TRUE)
general_avg_row_alt <- data.frame(Category = "General Average", 
                                  t(global_means_alt))
colnames(general_avg_row_alt) <- colnames(alternative_summary)
alternative_summary <- rbind(alternative_summary, general_avg_row_alt)



print("---Alternative scenario summary: Final Profiles")
print(alternative_summary)
View(alternative_summary)

print("Distrubtion of the Alternative scenario clusters")
print(table(alternative_df$Cluster_Label))
View(alternative_df)


# saving the fully processed and labeled dataset to a CSV file.
write.csv2(final_profile_df, "Nomad_Cities_Alternative_Scenario_Result.csv", row.names = FALSE)



#--------------------------------------------------------------------------------------------------------------------
# L) WORLD MAP VISUALIZATION: GEOGRAPHIC DISTRIBUTION OF CLUSTERS
# In this section, we visualize the clustered cities on a world map to see their geographic distribution.
# Since our dataset does not contain coordinates (Lat/Lon), we will merge it with a geographic database.

# 1- Required Libraries -------------------------------------------------------
install.packages("maps")
install.packages("ggrepel")
library(maps)
library(ggplot2)
library(ggrepel)
library(dplyr)

# 2- Getting Coordinates ------------------------------------------------------
# We use the 'world.cities' dataset from the 'maps' package to get coordinates.
data(world.cities)

# We need to match city names. Numbeo often uses "City" or "City, Country".
# 'world.cities' uses simple names. Let's clean our city names for better matching.
# We are using 'alternative_df' from Scenario 2 as our final dataset.

map_data_prepared <- alternative_df
# Create a temporary column for matching (taking the part before the comma if exists)
map_data_prepared$Match_Name <- sapply(strsplit(as.character(map_data_prepared$City), ","), `[`, 1)

# Merging our data with world coordinates
# We filter world.cities to avoid duplicate names (taking the one with largest population usually works best)
world_cities_clean <- world.cities %>%
  arrange(desc(pop)) %>%
  distinct(name, .keep_all = TRUE)

map_data_final <- left_join(map_data_prepared, world_cities_clean, by = c("Match_Name" = "name"))

# Check for unmatched cities (optional info)
print(paste("Cities successfully mapped:", sum(!is.na(map_data_final$lat))))
print(paste("Cities missing coordinates:", sum(is.na(map_data_final$lat))))

# Remove cities with no coordinates found to prevent plotting errors
map_data_final <- na.omit(map_data_final)

# 3- Drawing the Map (Revised Version) -------------------------------
# You can delete the previous 'ggplot' block and paste this entirely.

world_map <- map_data("world")

ggplot() +
  # 1st Layer: World Map (Background)
  geom_polygon(data = world_map, aes(x = long, y = lat, group = group),
               fill = "#f5f5f5", color = "white", size = 0.1) +
  
  # 2nd Layer: City Points
  geom_point(data = map_data_final, aes(x = long, y = lat, color = Cluster_Label),
             size = 2.5, alpha = 0.8) +
  
  # Color Settings
  scale_color_manual(values = c("Elite eco Havens" = "#2ECC71",          
                                "Safe and Balanced Hubs" = "#3498DB",   
                                "Stressed Metropolises/Cities" = "#E74C3C")) + 
  
  # 3rd Layer: City Names (Updated Settings)
  geom_text_repel(data = map_data_final, aes(x = long, y = lat, label = City),
                  size = 2,                 # Font size reduced (to fit more labels)
                  max.overlaps = Inf,       # LIMIT REMOVED: Will no longer hide names (solves the warning)
                  min.segment.length = 0,   # Draws a line to every name
                  box.padding = 0.3,        # Reduced padding around labels
                  segment.color = "grey50", # Line color set to gray
                  segment.size = 0.2) +     # Line made thinner
  
  # Theme and Titles
  theme_minimal() +
  labs(title = "Digital Nomad Clusters: Global Distribution",
       subtitle = "Scenario 2: Purchasing Power, Safety, Cost, Pollution based Grouping",
       x = "Longitude", y = "Latitude",
       color = "Cluster Group") +
  
  theme(legend.position = "bottom",
        panel.grid.major = element_line(color = "#e0e0e0", linetype = "dashed"),
        panel.background = element_rect(fill = "aliceblue", color = NA))

# Saving the map (Saving in high resolution so names are readable when zoomed in)
ggsave("Kurtay_Nomad_Clusters_World_Map_Full.png", width = 16, height = 10, dpi = 300)

