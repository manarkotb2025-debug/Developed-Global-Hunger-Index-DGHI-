###### Load necessary packages &libraries #####
install.packages("janitor")
install.packages("writexl")
install.packages("mice")
install.packages("maps")
install.packages("gridExtra")   
install.packages("car")
install.packages("countrycode")
install.packages("ggridges")
install.packages("reshape2")
install.packages("plotly")
install.packages("readxl")
install.packages("GGally")
install.packages("corrplot")
install.packages("moments")
install.packages("lavaan")
install.packages("MVN")
install.packages("moments")
install.packages("psych")
install.packages("lavaan")  #for CFA

library(car)
library(gridExtra)              
library(dplyr)
library(stringr)
library(readxl)
library(janitor)
library(writexl)
library(mice)
library(ggplot2)
library(GGally)
library(corrplot)
library(maps)
library(wbacon)
library(countrycode)
library(ggridges)
library(moments)
library(plotly)


########## Read the data #######################################################
df <- read_excel("Countries (1).xlsx")
str(df)
summary(df)

########## Data cleaning #######################################################
sum(duplicated(df))
sum(is.na(df))
colSums(is.na(df))
missing_percentage <- colSums(is.na(df)) / nrow(df) * 100
print(missing_percentage)
sum(is.na(df)) / (nrow(df) * ncol(df)) * 100
Country_missing <- apply(df, 1, function(x) sum(is.na(x)))
names(Country_missing) <- df$country
Country_missing

# Detect outliers :
#1- Delete missing first
df_no_missing <- na.omit(df)
colSums(is.na(df_no_missing))  
nrow(df_no_missing)    
df_numeric <- df_no_missing[sapply(df_no_missing, is.numeric)]
wBACON(df_numeric)
plot(wBACON(df_numeric))

# Get max outlier
outlier_result <- wBACON(df_numeric)
print(outlier_result)
str(outlier_result)
outlier_indices <- which(outlier_result$subset == 0)
outlier_rows <- df_no_missing[outlier_indices, ]
print(outlier_rows)
max_outlier_index <- which.max(outlier_result$dist[outlier_result$subset == 0])
max_outlier_row <- df_no_missing[outlier_indices[max_outlier_index], ]
print(max_outlier_row)

# Drop max outlier (china) from the original data (data with missings)
df <- df[df$country != "China", ]
str(df)

# Missing imputation using predictive mean matching
imputed_data <- mice(df, m = 5, method = "pmm", ridge = 0.1, seed = 123)

# check skewed variables, since pmm method can not handle variables with skewness.
df_numeric <- df[sapply(df, is.numeric)]
skew_values <- sapply(df_numeric, skewness, na.rm = TRUE)
print(skew_values) # High skewness in agricultural production
hist(df$agricultural_production)

# Take the log for agr. variable to run the imputation, then take exp.
# log to run the imputation, then bace to the original values
df$agricultural_production <- log(df$agricultural_production)
hist(df$agricultural_production) # check the distribution, log is done 
imputed_data <- mice(df, m = 5, method = "pmm", ridge = 0.1, seed = 123)
completed_data_log <- complete(imputed_data, 1)
completed_data_log$agricultural_production <- exp(completed_data_log$agricultural_production)
summary(completed_data_log)

completed_data_log2 <- complete(imputed_data, 2)
summary(completed_data_log2)

completed_data_log3 <- complete(imputed_data, 3)
summary(completed_data_log3)

completed_data_log4 <- complete(imputed_data, 4)
summary(completed_data_log4)

completed_data_log5 <- complete(imputed_data, 5)
summary(completed_data_log5)

# all datamsets are almost the same
write.csv(completed_data_log, "imputed data.csv", row.names = FALSE)
df_completed <- read.csv("imputed data.csv")
summary(df_completed$agricultural_production)
summary(df_completed)
hist(df_completed$agricultural_production) # check the distribution (back again to the original dist.)

df_numeric_log <- df_completed[sapply(df_completed, is.numeric)]
wBACON(df_numeric_log)
plot(wBACON(df_numeric_log)) # let the outliers 



########## Descriptives ########################################################
##### Compute & plot heat map, ggpairs #####
numeric_data <- df_completed[, sapply(df_completed, is.numeric)]
hist(numeric_data$agricultural_production)
cor_matrix <- cor(numeric_data, use = "complete.obs")
new_names <- c('Child stunting', 'Undernourishment', 'Child wasting', 'Child mortality',
               'Unemployment rate', 'Food security', 'Political instability', 'Poverty',
               'Economic instability', 'GDP per capita', 'Agricultural production')
colnames(cor_matrix) <- new_names
rownames(cor_matrix) <- new_names
corrplot(cor_matrix, method = "color", type = "upper", tl.cex = 0.8,tl.col = "darkred", tl.srt = 45)
pa <- ggpairs(numeric_data, columnLabels = c('Child stunting', 'Undernourishment', 'Child wasting', 'Child mortality', 'Unemployment rate', 'Food security'
                                       , 'Political instability', 'Poverty', 'Economic instability', 'GDP per capita', 'Agricultural production'))
pa + theme(
  axis.text = element_text(size = 0.7, color = "black"),
  strip.text = element_text(size = 8, face = "bold")
)

##### plot the countries map in the data set #####
write.csv(completed_data_log, "imputed data.csv", row.names = FALSE)
df_completed <- read.csv("imputed data.csv")
df_completed$country[df_completed$country == "Russian Federation"] <- "Russia"
df_completed$country[df_completed$country == "Bolivia (Plurinational State of)"] <- "Bolivia"
df_completed$country[df_completed$country == "Bosnia & Herzegovina"] <- "Bosnia and Herzegovina"
df_completed$country[df_completed$country == "Cabo Verde"] <- "Cape Verde"
df_completed$country[df_completed$country == "Congo (Republic of)"] <- "Republic of Congo"  # or "Congo"
df_completed$country[df_completed$country == "Côte D'Ivoire"] <- "Ivory Coast"
df_completed$country[df_completed$country == "Eswatini"] <- "Swaziland"
df_completed$country[df_completed$country == "Guinea Bissau"] <- "Guinea-Bissau"
df_completed$country[df_completed$country == "Korea (Democratic People's Republic)"] <- "North Korea"
df_completed$country[df_completed$country == "Lao People’s Democratic Republic (Laos)"] <- "Laos"
df_completed$country[df_completed$country == "Moldova (Republic of)"] <- "Moldova"
df_completed$country[df_completed$country == "Syrian Arab Republic"] <- "Syria"
df_completed$country[df_completed$country == "Tanzania (United Rep. of)"] <- "Tanzania"
df_completed$country[df_completed$country == "Trinidad & Tobago"] <- "Trinidad and Tobago"
df_completed$country[df_completed$country == "Türkiye"] <- "Turkey"
df_completed$country[df_completed$country == "Venezuela (Bolivarian Republic of)"] <- "Venezuela"
df_completed$country[df_completed$country == "Trinidad and Tobago"] <- "Trinidad"
df_completed$country[df_completed$country == "Viet Nam"] <- "Vietnam"
df_completed$country[df_completed$country == "Bolivia (Plurinational State of)"] <- "Bolivia"
write.csv(df_completed, "imputed data updated.csv", row.names = FALSE)
df_completed <- read.csv("imputed data updated.csv")
world_map <- map_data("world")
countries_in_data <- unique(df_completed$country)
world_map <- world_map %>%
  mutate(is_in_data = ifelse(region %in% countries_in_data, "In Data", "Rest of the World"))
label_coords <- world_map %>%
  filter(region %in% countries_in_data) %>%
  group_by(region) %>%
  summarise(long = mean(range(long)), lat = mean(range(lat)))
ggplot(world_map, aes(x = long, y = lat, group = group, fill = is_in_data)) +
  geom_polygon(color = "black") +
  geom_text(data = label_coords, aes(x = long, y = lat, label = region),
            size = 1.2, color = "black", fontface = "plain", inherit.aes = FALSE) +
  coord_fixed(ratio = 1.1) +
  scale_fill_manual(values = c("In Data" = "darkred", "Rest of the World" = "lightgray")) +
  theme_minimal() +
  labs(title = "Countries covered in the dataset") +
  theme(legend.position = "none")

##### Boxplot to check outlier #####
par(mfrow = c(3,4)) #Reset plotting area
boxplot(df_completed$undernourishment, col = "darkorchid4", main = "Boxplot of undernourishment")
boxplot(df_completed$child_wasting, col = "deeppink4", main = "Boxplot of child wasting")
boxplot(df_completed$child_stunting, col = "firebrick4", main = "Boxplot of child stunting")
boxplot(df_completed$child_mortality, col = "royalblue4", main = "Boxplot of child mortality")
boxplot(df_completed$unemployment_rate, col = "salmon4", main = "Boxplot of unemployment rate")
boxplot(df_completed$food_security, col = "slategray4", main = "Boxplot of food security")
boxplot(df_completed$poverty, col = "darkseagreen4", main = "Boxplot of poverty")
boxplot(df_completed$economic_instability, col = "darkorange4", main = "Boxplot of economic instability")
boxplot(df_completed$gdp_per_capita, col = "gold4", main = "Boxplot of GDP per capita")
boxplot(df_completed$political_instability, col = "burlywood4", main = "Boxplot of political instability")
boxplot(df_completed$agricultural_production, col = "darkolivegreen4", main = "Boxplot of agricultural production")
layout(1)

##### Histogram for numeric variable #####
h1 <- ggplot(df_completed, aes(undernourishment)) +
  geom_histogram(bins = 12, fill = "darkorchid4", color = "darkorchid2", aes(y = after_stat(density))) +
  geom_density(color = "darkorchid2", linewidth = 1.2) +
  labs(
    title = "Histogram of undernourishment with density curve",
    x = "Undernourishment (%)",
    y = "Density"
  ) +theme_minimal()
print(h1)
h2 <- ggplot(df_completed, aes(child_wasting)) +
  geom_histogram(bins = 12, fill = "deeppink4", color = "deeppink2", aes(y = after_stat(density))) +
  geom_density(color = "deeppink2", linewidth = 1.2) +
  labs(
    title = "Histogram of child wasting with density curve",
    x = "Child wasting (%)",
    y = "Density"
  ) +theme_minimal()
print(h2)
h3 <- ggplot(df_completed, aes(child_stunting)) +
  geom_histogram(bins = 12, fill = "firebrick4", color = "firebrick2", aes(y = after_stat(density))) +
  geom_density(color = "firebrick2", linewidth = 1.2) +
  labs(
    title = "Histogram of child stunting with density curve",
    x = "Child stunting (%)",
    y = "Density"
  ) +theme_minimal()
print(h3)
h4 <- ggplot(df_completed, aes(child_mortality)) +
  geom_histogram(bins = 12, fill = "royalblue4", color = "royalblue2", aes(y = after_stat(density))) +
  geom_density(color = "royalblue2", linewidth = 1.2) +
  labs(
    title = "Histogram of child mortality with density curve",
    x = "Child mortality (%)",
    y = "Density"
  ) +theme_minimal()
print(h4)
h5 <- ggplot(df_completed, aes(unemployment_rate)) +
  geom_histogram(bins = 12, fill = "salmon4", color = "salmon2", aes(y = after_stat(density))) +
  geom_density(color = "salmon2", linewidth = 1.2) +
  labs(
    title = "Histogram of unemployment rate with density curve",
    x = "Unemployment rate (%)",
    y = "Density"
  ) +theme_minimal()
print(h5)
h6 <- ggplot(df_completed, aes(food_security)) +
  geom_histogram(bins = 12, fill = "slategray4", color = "slategray2", aes(y = after_stat(density))) +
  geom_density(color = "slategray2", linewidth = 1.2) +
  labs(
    title = "Histogram of food security with density curve",
    x = "Food security",
    y = "Density"
  ) +theme_minimal()
print(h6)
h7 <- ggplot(df_completed, aes(poverty)) +
  geom_histogram(bins = 12, fill = "darkseagreen4", color = "darkseagreen2", aes(y = after_stat(density))) +
  geom_density(color = "darkseagreen2", linewidth = 1.2) +
  labs(
    title = "Histogram of poverty with density curve",
    x = "Poverty (%)",
    y = "Density"
  ) +theme_minimal()
print(h7)
h8 <- ggplot(df_completed, aes(economic_instability)) +
  geom_histogram(bins = 12, fill = "darkorange4", color = "darkorange2", aes(y = after_stat(density))) +
  geom_density(color = "darkorange2", linewidth = 1.2) +
  labs(
    title = "Histogram of economic instability with density curve",
    x = "Economic instability",
    y = "Density"
  ) +theme_minimal()
print(h8)
h9 <- ggplot(df_completed, aes(gdp_per_capita)) +
  geom_histogram(bins = 12, fill = "gold4", color = "gold2", aes(y = after_stat(density))) +
  geom_density(color = "gold2", linewidth = 1.2) +
  labs(
    title = "Histogram of GDP per capita with density curve",
    x = "GDP per capita",
    y = "Density"
  ) +theme_minimal()
print(h9)
h10 <- ggplot(df_completed, aes(political_instability)) +
  geom_histogram(bins = 12, fill = "burlywood4", color = "burlywood2", aes(y = after_stat(density))) +
  geom_density(color = "burlywood2", linewidth = 1.2) +
  labs(
    title = "Histogram of political instability with density curve",
    x = "Political instability (%)",
    y = "Density"
  ) +theme_minimal()
print(h10)
h11 <- ggplot(df_completed, aes(agricultural_production)) +
  geom_histogram(bins = 12, fill = "darkolivegreen4", color = "darkolivegreen2", aes(y = after_stat(density))) +
  geom_density(color = "darkolivegreen2", linewidth = 1.2) +
  labs(
    title = "Histogram of agricultural production with density curve",
    x = "Agricultural production",
    y = "Density"
  ) +theme_minimal()
print(h11)
grid.arrange(h1, h2, h3, h4, h5, h6, h7, h8, h9, h10, h11, nrow = 4, ncol = 3)

##### KDE plot #####
k1 <- ggplot(df_completed, aes(x = undernourishment)) +
  geom_density(fill = "darkorchid2", alpha = 0.5, color = "darkorchid4") +
  labs( title = "Distribution of undernourishment",
        x = "Undernourishment (%)",
        y = "Density") +
  theme_minimal()
print(k1)
k2 <- ggplot(df_completed, aes(x = child_wasting)) +
  geom_density(fill = "deeppink2", alpha = 0.5, color = "deeppink4") +
  labs( title = "Distribution of child wasting",
        x = "Child wasting (%)",
        y = "Density") +
  theme_minimal()
print(k2)
k3 <- ggplot(df_completed, aes(x = child_stunting)) +
  geom_density(fill = "firebrick2", alpha = 0.5, color = "firebrick4") +
  labs( title = "Distribution of child stunting",
        x = "Child stunting (%)",
        y = "Density") +
  theme_minimal()
print(k3)
k4 <- ggplot(df_completed, aes(x = child_mortality)) +
  geom_density(fill = "royalblue2", alpha = 0.5, color = "royalblue4") +
  labs( title = "Distribution of child mortality",
        x = "Child mortality (%)",
        y = "Density") +
  theme_minimal()
print(k4)
k5 <- ggplot(df_completed, aes(x = unemployment_rate)) +
  geom_density(fill = "salmon2", alpha = 0.5, color = "salmon4") +
  labs( title = "Distribution of unemployment rate",
        x = "Unemployment rate (%)",
        y = "Density") +
  theme_minimal()
print(k5)
k6 <- ggplot(df_completed, aes(x = food_security)) +
  geom_density(fill = "slategray2", alpha = 0.5, color = "slategray4") +
  labs( title = "Distribution of food security",
        x = "Food security",
        y = "Density") +
  theme_minimal()
print(k6)
k7 <- ggplot(df_completed, aes(x = poverty)) +
  geom_density(fill = "darkseagreen2", alpha = 0.5, color = "darkseagreen4") +
  labs( title = "Distribution of poverty",
        x = "Poverty (%)",
        y = "Density") +
  theme_minimal()
print(k7)
k8 <- ggplot(df_completed, aes(x = economic_instability)) +
  geom_density(fill = "darkorange2", alpha = 0.5, color = "darkorange4") +
  labs( title = "Distribution of economic instability",
        x = "Economic instability",
        y = "Density") +
  theme_minimal()
print(k8)
k9 <- ggplot(df_completed, aes(x = gdp_per_capita)) +
  geom_density(fill = "gold2", alpha = 0.5, color = "gold4") +
  labs( title = "Distribution of GDP per capita",
        x = "GDP per capita",
        y = "Density") +
  theme_minimal()
print(k9)
k10 <- ggplot(df_completed, aes(x = political_instability)) +
  geom_density(fill = "burlywood2", alpha = 0.5, color = "burlywood4") +
  labs( title = "Distribution of political instability",
        x = "Political instability (%)",
        y = "Density") +
  theme_minimal()
print(k10)
k11 <- ggplot(df_completed, aes(x = agricultural_production)) +
  geom_density(fill = "darkolivegreen2", alpha = 0.5, color = "darkolivegreen4") +
  labs( title = "Distribution of agricultural production",
        x = "Agricultural production",
        y = "Density") +
  theme_minimal()
print(k11)
grid.arrange(k1, k2, k3, k4, k5, k6, k7, k8, k9, k10, k11, nrow = 4, ncol = 3)

##### Violin plot #####
v1 <- ggplot(df_completed, aes(x = "", y = undernourishment)) +
  geom_violin(fill = "darkorchid4", color = "black") +
  theme_minimal() +
  labs(title = "Violin Plot of undernourishment", y = "Undernourishment (%)") +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())

v2 <- ggplot(df_completed, aes(x = "", y = child_wasting)) +
  geom_violin(fill = "deeppink4", color = "black") +
  theme_minimal() +
  labs(title = "Violin Plot of child wasting", y = "Child wasting (%)") +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())

v3 <- ggplot(df_completed, aes(x = "", y = child_stunting)) +
  geom_violin(fill = "firebrick4", color = "black") +
  theme_minimal() +
  labs(title = "Violin Plot of child stunting", y = "Child stunting (%)") +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())
v4 <- ggplot(df_completed, aes(x = "", y = child_mortality)) +
  geom_violin(fill = "royalblue4", color = "black") +
  theme_minimal() +
  labs(title = "Violin Plot of child mortality", y = "Child mortality (%)") +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())
v5 <- ggplot(df_completed, aes(x = "", y = unemployment_rate)) +
  geom_violin(fill = "salmon4", color = "black") +
  theme_minimal() +
  labs(title = "Violin Plot of unemployment rate", y = "Unemployment rate (%)") +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())
v6 <- ggplot(df_completed, aes(x = "", y = food_security)) +
  geom_violin(fill = "slategray4", color = "black") +
  theme_minimal() +
  labs(title = "Violin Plot of food security", y = "food security") +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())
v7 <- ggplot(df_completed, aes(x = "", y = poverty)) +
  geom_violin(fill = "darkseagreen4", color = "black") +
  theme_minimal() +
  labs(title = "Violin Plot of poverty", y = "Poverty (%)") +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())
v8 <- ggplot(df_completed, aes(x = "", y = economic_instability)) +
  geom_violin(fill = "darkorange4", color = "black") +
  theme_minimal() +
  labs(title = "Violin Plot of economic instability", y = "economic instability") +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())
v9 <- ggplot(df_completed, aes(x = "", y = gdp_per_capita)) +
  geom_violin(fill = "gold4", color = "black") +
  theme_minimal() +
  labs(title = "Violin Plot of GDP per capita", y = "GDP per capita") +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())
v10 <- ggplot(df_completed, aes(x = "", y = political_instability)) +
  geom_violin(fill = "burlywood4", color = "black") +
  theme_minimal() +
  labs(title = "Violin Plot of political instability", y = "Political instability (%)") +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())
v11 <- ggplot(df_completed, aes(x = "", y = agricultural_production)) +
  geom_violin(fill = "darkolivegreen4", color = "black") +
  theme_minimal() +
  labs(title = "Violin Plot of agricultural production", y = "Agricultural production") +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())
grid.arrange(v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, nrow = 4, ncol = 3)

#### Convert countries to continents ####
df_completed$continent <- countrycode(sourcevar = df_completed$country,
                                      origin = "country.name",
                                      destination = "Continent")
continent_means <- df_completed %>%
  group_by(continent) %>%
  summarise(across(where(is.numeric), \(x) mean(x, na.rm = TRUE)))

##### Ridge line plot #####
R1 <- ggplot(df_completed, aes(x = undernourishment, y = continent, fill = continent)) +
  geom_density_ridges(scale = 1.5, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Ridgeline plot of undernourishment by continent",
       x = "Undernourishment (%)",
       y = "Continent") +
  theme(legend.position = "none")
R2 <- ggplot(df_completed, aes(x = child_wasting, y = continent, fill = continent)) +
  geom_density_ridges(scale = 1.5, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Ridgeline plot of child wasting by continent",
       x = "Child wasting (%)",
       y = "Continent") +
  theme(legend.position = "none")
R3 <- ggplot(df_completed, aes(x = child_stunting, y = continent, fill = continent)) +
  geom_density_ridges(scale = 1.5, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Ridgeline plot of child stunting by continent",
       x = "Child stunting (%)",
       y = "Continent") +
  theme(legend.position = "none")
R4 <- ggplot(df_completed, aes(x = child_mortality, y = continent, fill = continent)) +
  geom_density_ridges(scale = 1.5, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Ridgeline plot of child mortality by continent",
       x = "Child mortality (%)",
       y = "Continent") +
  theme(legend.position = "none")
R5 <- ggplot(df_completed, aes(x = unemployment_rate, y = continent, fill = continent)) +
  geom_density_ridges(scale = 1.5, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Ridgeline plot of unemployment rate by continent",
       x = "Unemployment rate (%)",
       y = "Continent") +
  theme(legend.position = "none")
R6 <- ggplot(df_completed, aes(x = food_security, y = continent, fill = continent)) +
  geom_density_ridges(scale = 1.5, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Ridgeline plot of food security by continent",
       x = "Food security",
       y = "Continent") +
  theme(legend.position = "none")
R7 <- ggplot(df_completed, aes(x = poverty, y = continent, fill = continent)) +
  geom_density_ridges(scale = 1.5, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Ridgeline plot of poverty by continent",
       x = "Poverty (%)",
       y = "Continent") +
  theme(legend.position = "none")
R8 <- ggplot(df_completed, aes(x = economic_instability, y = continent, fill = continent)) +
  geom_density_ridges(scale = 1.5, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Ridgeline plot of economic instability by continent",
       x = "Economic instability",
       y = "Continent") +
  theme(legend.position = "none")
R9 <- ggplot(df_completed, aes(x = gdp_per_capita, y = continent, fill = continent)) +
  geom_density_ridges(scale = 1.5, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Ridgeline plot of GDP per capita by continent",
       x = "GDP per capita",
       y = "Continent") +
  theme(legend.position = "none")
R10 <- ggplot(df_completed, aes(x = political_instability, y = continent, fill = continent)) +
  geom_density_ridges(scale = 1.5, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Ridgeline plot of political instability by continent",
       x = "Political instability (%)",
       y = "Continent") +
  theme(legend.position = "none")
R11 <- ggplot(df_completed, aes(x = agricultural_production, y = continent, fill = continent)) +
  geom_density_ridges(scale = 1.5, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Ridgeline plot of agricultural production by continent",
       x = "Agricultural_production",
       y = "Continent") +
  theme(legend.position = "none")
grid.arrange(R1, R2, R3, R4, R5, R6, R7, R8, R9, R10, R11, nrow = 4, ncol = 3)

##### Scatter plot #####
#Undernourishment
ggplot(df_completed, aes(x = child_wasting, y = undernourishment, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "darkorchid4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of child wasting vs. undernourishment by continent",
        x = "Child wasting (%)",
        y = "Undernourishment (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")


ggplot(df_completed, aes(x = child_stunting, y = undernourishment, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "darkorchid4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of child stunting vs. undernourishment by continent",
        x = "Child stunting (%)",
        y = "Undernourishment (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = child_mortality, y = undernourishment, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "darkorchid4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of child mortality vs. undernourishment by continent",
        x = "Child mortality (%)",
        y = "Undernourishment (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = unemployment_rate, y = undernourishment, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "darkorchid4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of unemployment rate vs. undernourishment by continent",
        x = "Unemployment rate (%)",
        y = "Undernourishment (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = food_security, y = undernourishment, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "darkorchid4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of food security vs. undernourishment by continent",
        x = "Food security",
        y = "Undernourishment (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = poverty, y = undernourishment, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "darkorchid4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of poverty vs. undernourishment by continent",
        x = "Poverty (%)",
        y = "Undernourishment (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = economic_instability, y = undernourishment, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "darkorchid4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of economic instability vs. undernourishment by continent",
        x = "Economic instability",
        y = "Undernourishment (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = gdp_per_capita, y = undernourishment, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "darkorchid4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of GDP per capita vs. undernourishment by continent",
        x = "GDP per capita",
        y = "Undernourishment (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = political_instability, y = undernourishment, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "darkorchid4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of political instability vs. undernourishment by continent",
        x = "Political instability (%)",
        y = "Undernourishment (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = agricultural_production, y = undernourishment, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "darkorchid4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of agricultural production vs. undernourishment by continent",
        x = "Agricultural production",
        y = "Undernourishment (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")
# Child wasting
ggplot(df_completed, aes(x = child_stunting, y = child_wasting, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "deeppink4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of child stunting vs. child wasting by continent",
        x = "Child stunting (%)",
        y = "Child wasting (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = child_mortality, y = child_wasting, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "deeppink4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of child mortality vs. child wasting by continent",
        x = "child mortality (%)",
        y = "Child wasting (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = unemployment_rate, y = child_wasting, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "deeppink4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of unemployment rate vs. child wasting by continent",
        x = "Unemployment rate (%)",
        y = "Child wasting (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = food_security, y = child_wasting, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "deeppink4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of food security vs. child wasting by continent",
        x = "Food security",
        y = "Child wasting (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = poverty, y = child_wasting, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "deeppink4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of poverty vs. child wasting by continent",
        x = "Poverty (%)",
        y = "Child wasting (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = economic_instability, y = child_wasting, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "deeppink4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of economic instability vs. child wasting by continent",
        x = "Economic instability",
        y = "Child wasting (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = gdp_per_capita, y = child_wasting, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "deeppink4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of GDP per capita vs. child wasting by continent",
        x = "GDP per capita",
        y = "Child wasting (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = political_instability, y = child_wasting, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "deeppink4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of political instability vs. child wasting by continent",
        x = "Political instability (%)",
        y = "Child wasting (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = agricultural_production, y = child_wasting, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "deeppink4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of agricultural production vs. child wasting by continent",
        x = "Agricultural production",
        y = "Child wasting (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

#child stunting
ggplot(df_completed, aes(x = child_mortality, y = child_stunting, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "firebrick4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of child mortality vs. child stunting by continent",
        x = "Child mortality (%)",
        y = "Child stunting (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = unemployment_rate, y = child_stunting, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "firebrick4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of unemployment rate vs. child stunting by continent",
        x = "Unemployment rate (%)",
        y = "Child stunting (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = food_security, y = child_stunting, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "firebrick4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of food security vs. child stunting by continent",
        x = "Food security",
        y = "Child stunting (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = poverty, y = child_stunting, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "firebrick4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of poverty vs. child stunting by continent",
        x = "Poverty (%)",
        y = "Child stunting (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = economic_instability, y = child_stunting, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "firebrick4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of economic instability vs. child stunting by continent",
        x = "Economic instability",
        y = "Child stunting (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = gdp_per_capita, y = child_stunting, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "firebrick4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of GDP per capita vs. child stunting by continent",
        x = "GDP per capita",
        y = "Child stunting (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = political_instability, y = child_stunting, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "firebrick4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of political instability vs. child stunting by continent",
        x = "Political instability (%)",
        y = "Child stunting (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = agricultural_production, y = child_stunting, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "firebrick4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of agricultural production vs. child stunting by continent",
        x = "Agricultural production",
        y = "Child stunting (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

#child mortality
ggplot(df_completed, aes(x = unemployment_rate, y = child_mortality, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "royalblue4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of unemployment rate vs. child mortality by continent",
        x = "Unemployment rate (%)",
        y = "Child mortality (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = food_security, y = child_mortality, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "royalblue4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of food security vs. child mortality by continent",
        x = "Food security",
        y = "Child mortality (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = poverty, y = child_mortality, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "royalblue4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of poverty vs. child mortality by continent",
        x = "Poverty (%)",
        y = "Child mortality (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = economic_instability, y = child_mortality, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "royalblue4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of economic instability vs. child mortality by continent",
        x = "Economic instability",
        y = "Child mortality (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = gdp_per_capita, y = child_mortality, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "royalblue4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of GDP per capita vs. child mortality by continent",
        x = "GDP per capita",
        y = "Child mortality (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = political_instability, y = child_mortality, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "royalblue4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of political instability vs. child mortality by continent",
        x = "Political instability (%)",
        y = "Child mortality (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = agricultural_production, y = child_mortality, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "royalblue4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of agricultural production vs. child mortality by continent",
        x = "Agricultural production",
        y = "Child mortality (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")
#Unemployment rate
ggplot(df_completed, aes(x = food_security, y = unemployment_rate, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "salmon4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of food security vs. unemployment rate by continent",
        x = "Food security",
        y = "Unemployment rate (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = poverty, y = unemployment_rate, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "salmon4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of poverty vs. unemployment rate by continent",
        x = "Poverty (%)",
        y = "Unemployment rate (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = economic_instability, y = unemployment_rate, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "salmon4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of economic instability vs. unemployment rate by continent",
        x = "Economic instability",
        y = "Unemployment rate (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = gdp_per_capita, y = unemployment_rate, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "salmon4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of GDP per capita vs. unemployment rate by continent",
        x = "GDP per capita",
        y = "Unemployment rate (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = political_instability, y = unemployment_rate, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "salmon4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of political instability vs. unemployment rate by continent",
        x = "Political instability (%)",
        y = "Unemployment rate (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = agricultural_production, y = unemployment_rate, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "salmon4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of agricultural production vs. unemployment rate by continent",
        x = "Agricultural production",
        y = "Unemployment rate (%)",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

#Food security
ggplot(df_completed, aes(x = poverty, y = food_security, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "slategray4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of poverty vs. food security by continent",
        x = "Poverty (%)",
        y = "Food security",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = economic_instability, y = food_security, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "slategray4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of economic instability vs. food security by continent",
        x = "Economic instability",
        y = "Food security",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = gdp_per_capita, y = food_security, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "slategray4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of GDP per capita vs. food security by continent",
        x = "GDP per capita",
        y = "Food security",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = political_instability, y = food_security, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "slategray4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of political instability vs. food security by continent",
        x = "Political instability (%)",
        y = "Food security",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

ggplot(df_completed, aes(x = agricultural_production, y = food_security, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "slategray4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of agricultural production vs. food security by continent",
        x = "Agricultural production",
        y = "Food security",
        color = "Continent") +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue", linetype = "solid")

#Poverty
ggplot(df_completed, aes(x = economic_instability, y = poverty, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "darkseagreen4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of economic instability vs. poverty by continent",
        x = "Economic instability",
        y = "Poverty (%)",
        color = "Continent")

ggplot(df_completed, aes(x = gdp_per_capita, y = poverty, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "darkseagreen4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of GDP per capita vs. poverty by continent",
        x = "GDP per capita",
        y = "Poverty (%)",
        color = "Continent")

ggplot(df_completed, aes(x = political_instability, y = poverty, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "darkseagreen4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of political instability vs. poverty by continent",
        x = "Political instability (%)",
        y = "Poverty (%)",
        color = "Continent")

ggplot(df_completed, aes(x = agricultural_production, y = poverty, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "darkseagreen4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of agricultural production vs. poverty by continent",
        x = "Agricultural production",
        y = "Poverty (%)",
        color = "Continent")

#Economic instability
ggplot(df_completed, aes(x = gdp_per_capita, y = economic_instability, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "darkorange4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of GDP per capita vs. economic instability by continent",
        x = "GDP per capita",
        y = "Economic instability",
        color = "Continent")

ggplot(df_completed, aes(x = political_instability, y = economic_instability, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "darkorange4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of political instability vs. economic instability by continent",
        x = "Political instability (%)",
        y = "Economic instability",
        color = "Continent")

ggplot(df_completed, aes(x = agricultural_production, y = economic_instability, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "darkorange4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of agricultural production vs. economic instability by continent",
        x = "Agricultural production",
        y = "Economic instability",
        color = "Continent")

#GDP per capita
ggplot(df_completed, aes(x = political_instability, y = gdp_per_capita, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "gold4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of political instability vs. GDP per capita by continent",
        x = "Political instability (%)",
        y = "GDP per capita",
        color = "Continent")

ggplot(df_completed, aes(x = agricultural_production, y = gdp_per_capita, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "gold4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of agricultural production vs. GDP per capita by continent",
        x = "Agricultural production",
        y = "GDP per capita",
        color = "Continent")

#Political instability
ggplot(df_completed, aes(x = agricultural_production, y = political_instability, color = continent)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_smooth(method = "loess", se = FALSE, color = "burlywood4", linetype = "dashed") +
  theme_minimal() +
  labs( title = "Scatter plot of agricultural production vs. political instability by continent",
        x = "Agricultural production",
        y = "Political instability (%)",
        color = "Continent")

##### Bar chart #####
B1 <- ggplot(continent_means, aes(x = continent, y = undernourishment)) +
  geom_bar(stat = "identity", fill = "darkorchid4") +
  labs( title = "Undernourishment by continent", 
        subtitle = "Comparison of undernourishment levels across continents",
        x = "Continent",
        y = "Undernourishment (%)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0, hjust = 1))

B2 <- ggplot(continent_means, aes(x = continent, y = child_wasting)) +
  geom_bar(stat = "identity", fill = "deeppink4") +
  labs( title = "Child wasting by continent", 
        subtitle = "Comparison of child wasting levels across continents",
        x = "Continent",
        y = "Child wasting (%)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0, hjust = 1))

B3 <- ggplot(continent_means, aes(x = continent, y = child_stunting)) +
  geom_bar(stat = "identity", fill = "firebrick4") +
  labs( title = "Child stunting by continent", 
        subtitle = "Comparison of child stunting levels across continents",
        x = "Continent",
        y = "Child stunting (%)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0, hjust = 1))

B4 <- ggplot(continent_means, aes(x = continent, y = child_mortality)) +
  geom_bar(stat = "identity", fill = "royalblue4") +
  labs( title = "Child mortality by continent", 
        subtitle = "Comparison of child mortality levels across continents",
        x = "Continent",
        y = "Child mortality (%)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0, hjust = 1))

B5 <- ggplot(continent_means, aes(x = continent, y = unemployment_rate)) +
  geom_bar(stat = "identity", fill = "salmon4") +
  labs( title = "Unemployment rate by continent", 
        subtitle = "Comparison of unemployment rate levels across continents",
        x = "Continent",
        y = "Unemployment rate (%)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0, hjust = 1))

B6 <- ggplot(continent_means, aes(x = continent, y = food_security)) +
  geom_bar(stat = "identity", fill = "slategray4") +
  labs( title = "Food security by continent", 
        subtitle = "Comparison of food security levels across continents",
        x = "Continent",
        y = "Food security (%)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0, hjust = 1))

B7 <- ggplot(continent_means, aes(x = continent, y = poverty)) +
  geom_bar(stat = "identity", fill = "darkseagreen4") +
  labs( title = "Poverty by continent", 
        subtitle = "Comparison of poverty levels across continents",
        x = "Continent",
        y = "Poverty (%)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0, hjust = 1))

B8 <- ggplot(continent_means, aes(x = continent, y = economic_instability)) +
  geom_bar(stat = "identity", fill = "darkorange4") +
  labs( title = "Economic instability by continent", 
        subtitle = "Comparison of economic instability levels across continents",
        x = "Continent",
        y = "Economic Instability (%)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0, hjust = 1))

B9 <- ggplot(continent_means, aes(x = continent, y = gdp_per_capita)) +
  geom_bar(stat = "identity", fill = "gold4") +
  labs( title = "GDP per capita by continent", 
        subtitle = "Comparison of GDP per capita levels across continents",
        x = "Continent",
        y = "GDP per capita (%)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0, hjust = 1))

B10 <- ggplot(continent_means, aes(x = continent, y = political_instability)) +
  geom_bar(stat = "identity", fill = "burlywood4") +
  labs( title = "Political instability by continent", 
        subtitle = "Comparison of political instability levels across continents",
        x = "Continent",
        y = "Political instability (%)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0, hjust = 1))

B11 <- ggplot(continent_means, aes(x = continent, y = agricultural_production)) +
  geom_bar(stat = "identity", fill = "darkolivegreen4") +
  labs( title = "Agricultural production by continent", 
        subtitle = "Comparison of agricultural production levels across continents",
        x = "Continent",
        y = "Agricultural production") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0, hjust = 1))

grid.arrange(B1, B2, B3, B4, B5, B6, B7, B8, B9, B10, B11, nrow = 4, ncol = 3)

##### Map plot #####
library(ggplot2)
library(dplyr)
library(maps)
library(readr)
world_map <- map_data("world")
df_completed$country <- recode(df_completed$country,
                               "United States of America" = "USA",
                               "Russian Federation" = "Russia"
)
map_data_merged <- left_join(world_map, df_completed, by = c("region" = "country"))
ggplot(map_data_merged, aes(x = long, y = lat, group = group, fill = undernourishment)) +
  geom_polygon(color = "black") +
  coord_fixed(ratio = 1.1) +
  scale_fill_gradientn(colors = c("white", "darkorchid2", "darkorchid4"),
                       na.value = "gray90",
                       name = "Undernourishment (%)") +
  theme_minimal() +
  labs(title = "Change map by country classification for undernourishment") +
  theme(legend.position = "right")

map_data_merged <- left_join(world_map, df_completed, by = c("region" = "country"))
ggplot(map_data_merged, aes(x = long, y = lat, group = group, fill = child_wasting)) +
  geom_polygon(color = "black") +
  coord_fixed(ratio = 1.1) +
  scale_fill_gradientn(colors = c("white", "deeppink2", "deeppink4"),
                       na.value = "gray90",
                       name = "Child wasting (%)") +
  theme_minimal() +
  labs(title = "Change map by country classification for child wasting") +
  theme(legend.position = "right")

map_data_merged <- left_join(world_map, df_completed, by = c("region" = "country"))
ggplot(map_data_merged, aes(x = long, y = lat, group = group, fill = child_stunting)) +
  geom_polygon(color = "black") +
  coord_fixed(ratio = 1.1) +
  scale_fill_gradientn(colors = c("white", "firebrick2", "firebrick4"),
                       na.value = "gray90",
                       name = "Child stunting (%)") +
  theme_minimal() +
  labs(title = "Change map by country classification for child stunting") +
  theme(legend.position = "right")

map_data_merged <- left_join(world_map, df_completed, by = c("region" = "country"))
ggplot(map_data_merged, aes(x = long, y = lat, group = group, fill = child_mortality)) +
  geom_polygon(color = "black") +
  coord_fixed(ratio = 1.1) +
  scale_fill_gradientn(colors = c("white", "royalblue2", "royalblue4"),
                       na.value = "gray90",
                       name = "Child mortality (%)") +
  theme_minimal() +
  labs(title = "Change map by country classification for child mortality") +
  theme(legend.position = "right")

map_data_merged <- left_join(world_map, df_completed, by = c("region" = "country"))
ggplot(map_data_merged, aes(x = long, y = lat, group = group, fill = unemployment_rate)) +
  geom_polygon(color = "black") +
  coord_fixed(ratio = 1.1) +
  scale_fill_gradientn(colors = c("white", "salmon2", "salmon4"),
                       na.value = "gray90",
                       name = "Unemployment rate (%)") +
  theme_minimal() +
  labs(title = "Change map by country classification for unemployment rate") +
  theme(legend.position = "right")

map_data_merged <- left_join(world_map, df_completed, by = c("region" = "country"))
ggplot(map_data_merged, aes(x = long, y = lat, group = group, fill = food_security)) +
  geom_polygon(color = "black") +
  coord_fixed(ratio = 1.1) +
  scale_fill_gradientn(colors = c("white", "slategray2", "slategray4"),
                       na.value = "gray90",
                       name = "Food security") +
  theme_minimal() +
  labs(title = "Change map by country classification for food security") +
  theme(legend.position = "right")
map_data_merged <- left_join(world_map, df_completed, by = c("region" = "country"))
ggplot(map_data_merged, aes(x = long, y = lat, group = group, fill = poverty)) +
  geom_polygon(color = "black") +
  coord_fixed(ratio = 1.1) +
  scale_fill_gradientn(colors = c("white", "darkseagreen2", "darkseagreen4"),
                       na.value = "gray90",
                       name = "Poverty (%)") +
  theme_minimal() +
  labs(title = "Change map by country classification for poverty") +
  theme(legend.position = "right")
map_data_merged <- left_join(world_map, df_completed, by = c("region" = "country"))
ggplot(map_data_merged, aes(x = long, y = lat, group = group, fill = economic_instability)) +
  geom_polygon(color = "black") +
  coord_fixed(ratio = 1.1) +
  scale_fill_gradientn(colors = c("white", "darkorange2", "darkorange4"),
                       na.value = "gray90",
                       name = "Economic instability") +
  theme_minimal() +
  labs(title = "Change map by country classification for economic instability") +
  theme(legend.position = "right")
map_data_merged <- left_join(world_map, df_completed, by = c("region" = "country"))
ggplot(map_data_merged, aes(x = long, y = lat, group = group, fill = gdp_per_capita)) +
  geom_polygon(color = "black") +
  coord_fixed(ratio = 1.1) +
  scale_fill_gradientn(colors = c("white", "gold2", "gold4"),
                       na.value = "gray90",
                       name = "GDP per capita") +
  theme_minimal() +
  labs(title = "Change map by country classification for GDP per capita") +
  theme(legend.position = "right")
map_data_merged <- left_join(world_map, df_completed, by = c("region" = "country"))
ggplot(map_data_merged, aes(x = long, y = lat, group = group, fill = political_instability)) +
  geom_polygon(color = "black") +
  coord_fixed(ratio = 1.1) +
  scale_fill_gradientn(colors = c("white", "burlywood2", "burlywood4"),
                       na.value = "gray90",
                       name = "Political instability (%)") +
  theme_minimal() +
  labs(title = "Change map by country classification for political instability") +
  theme(legend.position = "right")
map_data_merged <- left_join(world_map, df_completed, by = c("region" = "country"))
ggplot(map_data_merged, aes(x = long, y = lat, group = group, fill = agricultural_production)) +
  geom_polygon(color = "black") +
  coord_fixed(ratio = 1.1) +
  scale_fill_gradientn(colors = c("white", "darkolivegreen2", "darkolivegreen4"),
                       na.value = "gray90",
                       name = "Agricultural production") +
  theme_minimal() +
  labs(title = "Change map by country classification for agricultural production") +
  theme(legend.position = "right")

##### Box plot by continents #####
bc1 <- ggplot(df_completed, aes(x = continent, y = undernourishment, fill = continent)) +
  geom_boxplot(alpha = 0.7) +
  theme_minimal() +
  labs(
    title = "Boxplot of undernourishment by continent",
    x = "Continent",
    y = "Undernourishment (%)",
    fill = "Continent"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
bc2 <- ggplot(df_completed, aes(x = continent, y = child_wasting, fill = continent)) +
  geom_boxplot(alpha = 0.7) +
  theme_minimal() +
  labs(
    title = "Boxplot of child wasting by continent",
    x = "Continent",
    y = "Child wasting (%)",
    fill = "Continent"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
bc3 <- ggplot(df_completed, aes(x = continent, y = child_stunting, fill = continent)) +
  geom_boxplot(alpha = 0.7) +
  theme_minimal() +
  labs(
    title = "Boxplot of child stunting by continent",
    x = "Continent",
    y = "Child Stunting (%)",
    fill = "Continent"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
bc4 <- ggplot(df_completed, aes(x = continent, y = child_mortality, fill = continent)) +
  geom_boxplot(alpha = 0.7) +
  theme_minimal() +
  labs(
    title = "Boxplot of child mortality by continent",
    x = "Continent",
    y = "Child mortality (%)",
    fill = "Continent"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
bc5 <- ggplot(df_completed, aes(x = continent, y = unemployment_rate, fill = continent)) +
  geom_boxplot(alpha = 0.7) +
  theme_minimal() +
  labs(
    title = "Boxplot of unemployment rate by continent",
    x = "Continent",
    y = "Unemployment rate (%)",
    fill = "Continent"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
bc6 <- ggplot(df_completed, aes(x = continent, y = food_security, fill = continent)) +
  geom_boxplot(alpha = 0.7) +
  theme_minimal() +
  labs(
    title = "Boxplot of food security by continent",
    x = "Continent",
    y = "Food security",
    fill = "Continent"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
bc7 <- ggplot(df_completed, aes(x = continent, y = poverty, fill = continent)) +
  geom_boxplot(alpha = 0.7) +
  theme_minimal() +
  labs(
    title = "Boxplot of poverty by continent",
    x = "Continent",
    y = "Poverty (%)",
    fill = "Continent"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
bc8 <- ggplot(df_completed, aes(x = continent, y = economic_instability, fill = continent)) +
  geom_boxplot(alpha = 0.7) +
  theme_minimal() +
  labs(
    title = "Boxplot of economic instability by continent",
    x = "Continent",
    y = "Economic instability",
    fill = "Continent"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
bc9 <- ggplot(df_completed, aes(x = continent, y = gdp_per_capita, fill = continent)) +
  geom_boxplot(alpha = 0.7) +
  theme_minimal() +
  labs(
    title = "Boxplot of GDP per capita by continent",
    x = "Continent",
    y = "GDP per capita",
    fill = "Continent"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
bc10 <- ggplot(df_completed, aes(x = continent, y = political_instability, fill = continent)) +
  geom_boxplot(alpha = 0.7) +
  theme_minimal() +
  labs(
    title = "Boxplot of political instability by continent",
    x = "Continent",
    y = "Political instability (%)",
    fill = "Continent"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
bc11 <- ggplot(df_completed, aes(x = continent, y = agricultural_production, fill = continent)) +
  geom_boxplot(alpha = 0.7) +
  theme_minimal() +
  labs(
    title = "Boxplot of agricultural production by continent",
    x = "Continent",
    y = "Agricultural production",
    fill = "Continent"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

grid.arrange(bc1, bc2, bc3, bc4, bc5, bc6, bc7, bc8, bc9, bc10, bc11, nrow = 4, ncol = 3)

##### Scatter plot #####
s1 <- ggplot(df_completed, aes(x = child_wasting, y = undernourishment)) +
  geom_point(color= "darkorchid4") +
  geom_smooth(method = "lm", se = TRUE, color = "darkorchid2") +
  labs(title = "Scatter plot of child wasting vs undernourishment",
       x = "Child wasting (%)",
       y = "Undernourishment (%)")

s2 <- ggplot(df_completed, aes(x = child_stunting, y = undernourishment)) +
  geom_point(color= "darkorchid4") +
  geom_smooth(method = "lm", se = TRUE, color = "darkorchid2") +
  labs(title = "Scatter plot of child stunting vs undernourishment",
       x = "Child stunting (%)",
       y = "Undernourishment (%)")

s3 <- ggplot(df_completed, aes(x = child_mortality, y = undernourishment)) +
  geom_point(color= "darkorchid4") +
  geom_smooth(method = "lm", se = TRUE, color = "darkorchid2") +
  labs(title = "Scatter plot of child mortality vs undernourishment",
       x = "Child mortality (%)",
       y = "Undernourishment (%)")

s4 <- ggplot(df_completed, aes(x = unemployment_rate, y = undernourishment)) +
  geom_point(color= "darkorchid4") +
  geom_smooth(method = "lm", se = TRUE, color = "darkorchid2") +
  labs(title = "Scatter plot of unemployment rate vs undernourishment",
       x = "Unemployment rate (%)",
       y = "Undernourishment (%)")

s5 <- ggplot(df_completed, aes(x = food_security, y = undernourishment)) +
  geom_point(color= "darkorchid4") +
  geom_smooth(method = "lm", se = TRUE, color = "darkorchid2") +
  labs(title = "Scatter plot of food security vs undernourishment",
       x = "Food security",
       y = "Undernourishment (%)")

s6 <- ggplot(df_completed, aes(x = poverty, y = undernourishment)) +
  geom_point(color= "darkorchid4") +
  geom_smooth(method = "lm", se = TRUE, color = "darkorchid2") +
  labs(title = "Scatter plot of poverty vs undernourishment",
       x = "Poverty (%)",
       y = "Undernourishment (%)")

s7 <- ggplot(df_completed, aes(x = economic_instability, y = undernourishment)) +
  geom_point(color= "darkorchid4") +
  geom_smooth(method = "lm", se = TRUE, color = "darkorchid2") +
  labs(title = "Scatter plot of economic instability vs undernourishment",
       x = "Economic instability",
       y = "Undernourishment (%)")

s8 <- ggplot(df_completed, aes(x = gdp_per_capita, y = undernourishment)) +
  geom_point(color= "darkorchid4") +
  geom_smooth(method = "lm", se = TRUE, color = "darkorchid2") +
  labs(title = "Scatter plot of GDP per capita vs undernourishment",
       x = "GDP per capita",
       y = "Undernourishment (%)")

s9 <- ggplot(df_completed, aes(x = political_instability, y = undernourishment)) +
  geom_point(color= "darkorchid4") +
  geom_smooth(method = "lm", se = TRUE, color = "darkorchid2") +
  labs(title = "Scatter plot of political instability vs undernourishment",
       x = "Political instability (%)",
       y = "Undernourishment (%)")

s10 <- ggplot(df_completed, aes(x = agricultural_production, y = undernourishment)) +
  geom_point(color= "darkorchid4") +
  geom_smooth(method = "lm", se = TRUE, color = "darkorchid2") +
  labs(title = "Scatter plot of agricultural production vs undernourishment",
       x = "Agricultural production",
       y = "Undernourishment (%)")

grid.arrange(s1, s2, s3, s4, s5, s6, s7, s8, s9, s10, nrow = 4, ncol = 3)

s11 <- ggplot(df_completed, aes(x = child_stunting, y = child_wasting)) +
  geom_point(color= "deeppink4") +
  geom_smooth(method = "lm", se = TRUE, color = "deeppink2") +
  labs(title = "Scatter plot of child stunting vs child wasting",
       x = "Child stunting (%)",
       y = "Child wasting (%)")

s12 <- ggplot(df_completed, aes(x = child_mortality, y = child_wasting)) +
  geom_point(color= "deeppink4") +
  geom_smooth(method = "lm", se = TRUE, color = "deeppink2") +
  labs(title = "Scatter plot of child mortality vs child wasting",
       x = "Child mortality (%)",
       y = "Child wasting (%)")

s13 <- ggplot(df_completed, aes(x = unemployment_rate, y = child_wasting)) +
  geom_point(color= "deeppink4") +
  geom_smooth(method = "lm", se = TRUE, color = "deeppink2") +
  labs(title = "Scatter plot of unemployment rate vs child wasting",
       x = "Unemployment rate (%)",
       y = "Child wasting (%)")

s14 <- ggplot(df_completed, aes(x = food_security, y = child_wasting)) +
  geom_point(color= "deeppink4") +
  geom_smooth(method = "lm", se = TRUE, color = "deeppink2") +
  labs(title = "Scatter plot of food security vs child wasting",
       x = "Food security",
       y = "Child wasting (%)")

s15 <- ggplot(df_completed, aes(x = poverty, y = child_wasting)) +
  geom_point(color= "deeppink4") +
  geom_smooth(method = "lm", se = TRUE, color = "deeppink2") +
  labs(title = "Scatter plot of poverty vs child wasting",
       x = "Poverty (%)",
       y = "Child wasting (%)")

s16 <- ggplot(df_completed, aes(x = economic_instability, y = child_wasting)) +
  geom_point(color= "deeppink4") +
  geom_smooth(method = "lm", se = TRUE, color = "deeppink2") +
  labs(title = "Scatter plot of economic instability vs child wasting",
       x = "Economic instability",
       y = "Child wasting (%)")

s17 <- ggplot(df_completed, aes(x = gdp_per_capita, y = child_wasting)) +
  geom_point(color= "deeppink4") +
  geom_smooth(method = "lm", se = TRUE, color = "deeppink2") +
  labs(title = "Scatter plot of GDP per capita vs child wasting",
       x = "GDP per capita",
       y = "Child wasting (%)")

s18 <- ggplot(df_completed, aes(x = political_instability, y = child_wasting)) +
  geom_point(color= "deeppink4") +
  geom_smooth(method = "lm", se = TRUE, color = "deeppink2") +
  labs(title = "Scatter plot of political instability vs child wasting",
       x = "Political instability (%)",
       y = "Child wasting (%)")

s19 <- ggplot(df_completed, aes(x = agricultural_production, y = child_wasting)) +
  geom_point(color= "deeppink4") +
  geom_smooth(method = "lm", se = TRUE, color = "deeppink2") +
  labs(title = "Scatter plot of agricultural production vs child wasting",
       x = "Agricultural production",
       y = "Child wasting (%)")

grid.arrange(s11, s12, s13, s14, s15, s16, s17, s18, s19, nrow = 3, ncol = 3)

s20 <- ggplot(df_completed, aes(x = child_mortality, y = child_stunting)) +
  geom_point(color= "firebrick4") +
  geom_smooth(method = "lm", se = TRUE, color = "firebrick2") +
  labs(title = "Scatter plot of child mortality vs child stunting",
       x = "Child mortality (%)",
       y = "Child stunting (%)")

s21 <- ggplot(df_completed, aes(x = unemployment_rate, y = child_stunting)) +
  geom_point(color= "firebrick4") +
  geom_smooth(method = "lm", se = TRUE, color = "firebrick2") +
  labs(title = "Scatter plot of unemployment rate vs child stunting",
       x = "Unemployment rate (%)",
       y = "Child stunting (%)")

s22 <- ggplot(df_completed, aes(x = food_security, y = child_stunting)) +
  geom_point(color= "firebrick4") +
  geom_smooth(method = "lm", se = TRUE, color = "firebrick2") +
  labs(title = "Scatter plot of food security vs child stunting",
       x = "Food security",
       y = "Child stunting (%)")

s23 <- ggplot(df_completed, aes(x = poverty, y = child_stunting)) +
  geom_point(color= "firebrick4") +
  geom_smooth(method = "lm", se = TRUE, color = "firebrick2") +
  labs(title = "Scatter plot of poverty vs child stunting",
       x = "Poverty (%)",
       y = "Child stunting (%)")

s24 <- ggplot(df_completed, aes(x = economic_instability, y = child_stunting)) +
  geom_point(color= "firebrick4") +
  geom_smooth(method = "lm", se = TRUE, color = "firebrick2") +
  labs(title = "Scatter plot of economic instability vs child stunting",
       x = "Economic instability",
       y = "Child stunting (%)")

s25 <- ggplot(df_completed, aes(x = gdp_per_capita, y = child_stunting)) +
  geom_point(color= "firebrick4") +
  geom_smooth(method = "lm", se = TRUE, color = "firebrick2") +
  labs(title = "Scatter plot of GDP per capita vs child stunting",
       x = "GDP per capita",
       y = "Child stunting (%)")

s26 <- ggplot(df_completed, aes(x = political_instability, y = child_stunting)) +
  geom_point(color= "firebrick4") +
  geom_smooth(method = "lm", se = TRUE, color = "firebrick2") +
  labs(title = "Scatter plot of political instability vs child stunting",
       x = "Political instability (%)",
       y = "Child stunting (%)")

s27 <- ggplot(df_completed, aes(x = agricultural_production, y = child_stunting)) +
  geom_point(color= "firebrick4") +
  geom_smooth(method = "lm", se = TRUE, color = "firebrick2") +
  labs(title = "Scatter plot of agricultural production vs child stunting",
       x = "ِAgricultural production (%)",
       y = "Child stunting (%)")

grid.arrange(s20, s21, s22, s23, s24, s25, s26, s27, nrow = 3, ncol = 3)

s28 <- ggplot(df_completed, aes(x = unemployment_rate, y = child_mortality)) +
  geom_point(color= "royalblue4") +
  geom_smooth(method = "lm", se = TRUE, color = "royalblue2") +
  labs(title = "Scatter plot of unemployment rate vs child mortality",
       x = "Unemployment rate (%)",
       y = "Child mortality (%)")

s29 <- ggplot(df_completed, aes(x = food_security, y = child_mortality)) +
  geom_point(color= "royalblue4") +
  geom_smooth(method = "lm", se = TRUE, color = "royalblue2") +
  labs(title = "Scatter plot of food security vs child mortality",
       x = "Food security",
       y = "Child mortality (%)")

s30 <- ggplot(df_completed, aes(x = poverty, y = child_mortality)) +
  geom_point(color= "royalblue4") +
  geom_smooth(method = "lm", se = TRUE, color = "royalblue2") +
  labs(title = "Scatter plot of poverty vs child mortality",
       x = "Poverty (%)",
       y = "Child mortality (%)")

s31 <- ggplot(df_completed, aes(x = economic_instability, y = child_mortality)) +
  geom_point(color= "royalblue4") +
  geom_smooth(method = "lm", se = TRUE, color = "royalblue2") +
  labs(title = "Scatter plot of economic instability vs child mortality",
       x = "Economic instability",
       y = "Child mortality (%)")

s32 <- ggplot(df_completed, aes(x = gdp_per_capita, y = child_mortality)) +
  geom_point(color= "royalblue4") +
  geom_smooth(method = "lm", se = TRUE, color = "royalblue2") +
  labs(title = "Scatter plot of GDP per capita vs child mortality",
       x = "GDP per capita",
       y = "Child mortality (%)")

s33 <- ggplot(df_completed, aes(x = political_instability, y = child_mortality)) +
  geom_point(color= "royalblue4") +
  geom_smooth(method = "lm", se = TRUE, color = "royalblue2") +
  labs(title = "Scatter plot of political instability vs child mortality",
       x = "Political instability (%)",
       y = "Child mortality (%)")

s34 <- ggplot(df_completed, aes(x = agricultural_production, y = child_mortality)) +
  geom_point(color= "royalblue4") +
  geom_smooth(method = "lm", se = TRUE, color = "royalblue2") +
  labs(title = "Scatter plot of agricultural production vs child mortality",
       x = "Agricultural production",
       y = "Child mortality (%)")

grid.arrange(s28, s29, s30, s31, s32, s33, s34, nrow = 3, ncol = 3)

s35 <- ggplot(df_completed, aes(x = food_security, y = unemployment_rate)) +
  geom_point(color= "salmon4") +
  geom_smooth(method = "lm", se = TRUE, color = "salmon2") +
  labs(title = "Scatter plot of food security vs unemployment rate",
       x = "Food security",
       y = "Unemployment rate (%)")

s36 <- ggplot(df_completed, aes(x = poverty, y = unemployment_rate)) +
  geom_point(color= "salmon4") +
  geom_smooth(method = "lm", se = TRUE, color = "salmon2") +
  labs(title = "Scatter plot of poverty vs unemployment rate",
       x = "Poverty (%)",
       y = "Unemployment rate (%)")

s37 <- ggplot(df_completed, aes(x = economic_instability, y = unemployment_rate)) +
  geom_point(color= "salmon4") +
  geom_smooth(method = "lm", se = TRUE, color = "salmon2") +
  labs(title = "Scatter plot of food economic instability vs unemployment rate",
       x = "Economic instability",
       y = "Unemployment rate (%)")

s38 <- ggplot(df_completed, aes(x = gdp_per_capita, y = unemployment_rate)) +
  geom_point(color= "salmon4") +
  geom_smooth(method = "lm", se = TRUE, color = "salmon2") +
  labs(title = "Scatter plot of GDP per capita vs unemployment rate",
       x = "GDP per capita",
       y = "Unemployment rate (%)")

s39 <- ggplot(df_completed, aes(x = political_instability, y = unemployment_rate)) +
  geom_point(color= "salmon4") +
  geom_smooth(method = "lm", se = TRUE, color = "salmon2") +
  labs(title = "Scatter plot of political instability vs unemployment rate",
       x = "Political instability (%)",
       y = "Unemployment rate (%)")

s40 <- ggplot(df_completed, aes(x = agricultural_production, y = unemployment_rate)) +
  geom_point(color= "salmon4") +
  geom_smooth(method = "lm", se = TRUE, color = "salmon2") +
  labs(title = "Scatter plot of agricultural production vs unemployment rate",
       x = "Agricultural production",
       y = "Unemployment rate (%)")

grid.arrange(s35, s36, s37, s38, s39, s40, nrow = 2, ncol = 3)

s41 <- ggplot(df_completed, aes(x = poverty, y = food_security)) +
  geom_point(color= "slategray4") +
  geom_smooth(method = "lm", se = TRUE, color = "slategray2") +
  labs(title = "Scatter plot of poverty vs food security",
       x = "Poverty (%)",
       y = "Food security")

s42 <- ggplot(df_completed, aes(x = economic_instability, y = food_security)) +
  geom_point(color= "slategray4") +
  geom_smooth(method = "lm", se = TRUE, color = "slategray2") +
  labs(title = "Scatter plot of economic instability vs food security",
       x = "Economic instability",
       y = "Food security")

s43 <- ggplot(df_completed, aes(x = gdp_per_capita, y = food_security)) +
  geom_point(color= "slategray4") +
  geom_smooth(method = "lm", se = TRUE, color = "slategray2") +
  labs(title = "Scatter plot of GDP per capita vs food security",
       x = "GDP per capita",
       y = "Food security")

s44 <- ggplot(df_completed, aes(x = political_instability, y = food_security)) +
  geom_point(color= "slategray4") +
  geom_smooth(method = "lm", se = TRUE, color = "slategray2") +
  labs(title = "Scatter plot of political instability vs food security",
       x = "Political instability (%)",
       y = "Food security")

s45 <- ggplot(df_completed, aes(x = agricultural_production, y = food_security)) +
  geom_point(color= "slategray4") +
  geom_smooth(method = "lm", se = TRUE, color = "slategray2") +
  labs(title = "Scatter plot of agricultural production vs food security",
       x = "Agricultural production",
       y = "Food security")

grid.arrange(s41, s42, s43, s44, s45, nrow = 2, ncol = 3)

s46 <- ggplot(df_completed, aes(x = economic_instability, y = poverty)) +
  geom_point(color= "darkseagreen4") +
  geom_smooth(method = "lm", se = TRUE, color = "darkseagreen2") +
  labs(title = "Scatter plot of economic instability vs poverty",
       x = "Economic instability",
       y = "Poverty (%)")

s47 <- ggplot(df_completed, aes(x = gdp_per_capita, y = poverty)) +
  geom_point(color= "darkseagreen4") +
  geom_smooth(method = "lm", se = TRUE, color = "darkseagreen2") +
  labs(title = "Scatter plot of GDP per capita vs poverty",
       x = "GDP per capita",
       y = "Poverty (%)")

s48 <- ggplot(df_completed, aes(x = political_instability, y = poverty)) +
  geom_point(color= "darkseagreen4") +
  geom_smooth(method = "lm", se = TRUE, color = "darkseagreen2") +
  labs(title = "Scatter plot of political instability vs poverty",
       x = "Political instability (%)",
       y = "Poverty (%)")

s49 <- ggplot(df_completed, aes(x = agricultural_production, y = poverty)) +
  geom_point(color= "darkseagreen4") +
  geom_smooth(method = "lm", se = TRUE, color = "darkseagreen2") +
  labs(title = "Scatter plot of agricultural production vs poverty",
       x = "Agricultural production",
       y = "Poverty (%)")

grid.arrange(s46, s47, s48, s49, nrow = 2, ncol = 2)

s50 <- ggplot(df_completed, aes(x = gdp_per_capita, y = economic_instability)) +
  geom_point(color= "darkorange4") +
  geom_smooth(method = "lm", se = TRUE, color = "darkorange2") +
  labs(title = "Scatter plot of GDP per capita vs economic instability",
       x = "GDP per capita",
       y = "Economic instability")

s51 <- ggplot(df_completed, aes(x = political_instability, y = economic_instability)) +
  geom_point(color= "darkorange4") +
  geom_smooth(method = "lm", se = TRUE, color = "darkorange2") +
  labs(title = "Scatter plot of political instability vs economic instability",
       x = "Political instability (%)",
       y = "Economic instability")

s52 <- ggplot(df_completed, aes(x = agricultural_production, y = economic_instability)) +
  geom_point(color= "darkorange4") +
  geom_smooth(method = "lm", se = TRUE, color = "darkorange2") +
  labs(title = "Scatter plot of agricultural production vs economic instability",
       x = "Agricultural production",
       y = "Economic instability")

grid.arrange(s50, s51, s52, nrow = 1, ncol = 3)

s53 <- ggplot(df_completed, aes(x = political_instability, y = gdp_per_capita)) +
  geom_point(color= "gold4") +
  geom_smooth(method = "lm", se = TRUE, color = "gold2") +
  labs(title = "Scatter plot of political instability vs GDP per capita",
       x = "Political instability (%)",
       y = "GDP per capita")

s54 <- ggplot(df_completed, aes(x = agricultural_production, y = gdp_per_capita)) +
  geom_point(color= "gold4") +
  geom_smooth(method = "lm", se = TRUE, color = "gold2") +
  labs(title = "Scatter plot of agricultural production vs GDP per capita",
       x = "Agricultural production",
       y = "GDP per capita")

grid.arrange(s53, s54, nrow = 1, ncol = 2)

s55 <- ggplot(df_completed, aes(x = agricultural_production, y = political_instability)) +
  geom_point(color= "burlywood4") +
  geom_smooth(method = "lm", se = TRUE, color = "burlywood2") +
  labs(title = "Scatter plot of agricultural production vs political instability",
       x = "Agricultural production",
       y = "Political instability (%)")
print(s55)

##### Scatter #####
df_GHI <- read_excel("GHI_SCORES.xlsx")
str(df_GHI)
df_GHI$continent <- countrycode(sourcevar = df_GHI$Country,
                                origin = "country.name",
                                destination = "Continent")
scatter1 <- ggplot(df_GHI, aes(
  x = GHI_score,
  y = Undernourishment,
  color = continent,
  text = paste("Country:", Country,
               "<br>GHI score:", GHI_score,
               "<br>Undernourishment:", Undernourishment))) +
  geom_point(size = 3, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Interactive scatter plot: GHI score vs undernourishment",
       x = "GHI score", y = "Undernourishment (%)")

interactive_scatter1 <- ggplotly(scatter1, tooltip = "text")
print(interactive_scatter1)

scatter2 <- ggplot(df_GHI, aes(
  x = GHI_score,
  y = Child_wasting,
  color = continent,
  text = paste("Country:", Country,
               "<br>GHI score:", GHI_score,
               "<br>Child wasting:", Child_wasting))) +
  geom_point(size = 3, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Interactive scatter plot: GHI score vs child wasting",
       x = "GHI score", y = "Child wasting (%)")

interactive_scatter2 <- ggplotly(scatter2, tooltip = "text")
print(interactive_scatter2)

scatter3 <- ggplot(df_GHI, aes(
  x = GHI_score,
  y = Child_stunting,
  color = continent,
  text = paste("Country:", Country,
               "<br>GHI_score:", GHI_score,
               "<br>Child_stunting:", Child_stunting))) +
  geom_point(size = 3, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Interactive scatter plot: GHI score vs child stunting",
       x = "GHI score", y = "Child stunting (%)")

interactive_scatter3 <- ggplotly(scatter3, tooltip = "text")
print(interactive_scatter3)

scatter4 <- ggplot(df_GHI, aes(
  x = GHI_score,
  y = Child_mortality,
  color = continent,
  text = paste("Country:", Country,
               "<br>GHI_score:", GHI_score,
               "<br>Child_mortality:", Child_mortality))) +
  geom_point(size = 3, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Interactive scatter plot: GHI score vs child mortality",
       x = "GHI score", y = "Child mortality (%)")

interactive_scatter4 <- ggplotly(scatter4, tooltip = "text")
print(interactive_scatter4)


########## CFA #################################################################
install.packages("semPlot")

library(semPlot)
library(MVN)
library(lavaan)
library(psych)
library(car)

#1- Read the completed data ##
df_completed <- read.csv("imputed data updated.csv")
hist(df_completed$agricultural_production)
summary(df_completed)
names(df_completed)

#2- Correlation adequacy
# Kaiser-Meyer-Olkin (KMO) & Bartlett’s Test of Sphericity measures. 
KMO(df_completed[,2:12]) #MSA = 0.79 > 0.5 we can use factor analysis
#but Unemployment rate = 0.3, Economic instability = 0.2, Agricultural production = 0.3
# they are < 0.5, they do not fit well with the overall factor structure

cortest.bartlett(cor(df_completed[,2:12]), n = nrow(df_completed)) #p-value = 9.473945e-151 < 0.05
#the variables have significant correlations, CFA method can be used
#p-value is extremely small (< 0.05), variables do correlate enough to justify using factor analysis.

#3- Check assumptions.
# sample size (small sample)
dim(df_completed)

# Multivariate Normality (violated)
mvn_result <- mvn(data = df_completed[, 2:12], mvnTest = "mardia", multivariatePlot = "qq")
mvn_result$multivariateNormality 
mvn_result$univariateNormality
mvn_result$Descriptives 

# Linearity: The relationship between latent variables and observed variables is assumed to be linear.

# Multicollinearity (problem)
df_numeric <- df_completed[sapply(df_completed, is.numeric)]
X_scaled <- scale(df_numeric)
cor_matrix <- cor(X_scaled, use = "pairwise.complete.obs")  
eigen_result <- eigen(cor_matrix)
eigenvalues <- eigen_result$values
condition_index <- sqrt(max(eigenvalues) / eigenvalues)
multicollinearity <- ifelse(condition_index < 10, "Weak",
                            ifelse(condition_index < 30, "Moderate", "Strong"))
condition_table <- data.frame(
  Component = paste0("PC", seq_along(condition_index)),
  Eigenvalue = round(eigenvalues, 4),
  Condition_Index = round(condition_index, 2),
  Multicollinearity_Level = multicollinearity)
print(condition_table)

# develop index
#Baseline model 
scaled_data <- as.data.frame(scale(df_completed[, 2:12]))
model1 <- '
Hunger_index =~ child_stunting + undernourishment + child_wasting +
                child_mortality + unemployment_rate + food_security +
                political_instability + poverty + economic_instability +
                gdp_per_capita + agricultural_production
'
fit1 <- cfa(model1, data = scaled_data, estimator = "MLR", std.lv = TRUE)
summary(fit1, fit.measures = TRUE, standardized = TRUE)
modindices(fit1, sort = TRUE, minimum.value = 10)
#economic_instability, unemployment_rate & agricultural_production are not significant.

#Delete the lowest correlation = 0.2 & delete "Agricultural production"
model2 <- '
Hunger_index =~ child_stunting + undernourishment + child_wasting +
                child_mortality + unemployment_rate + food_security +
                political_instability + poverty + economic_instability +
                gdp_per_capita
'
fit2 <- cfa(model2, data = scaled_data, estimator = "MLR", std.lv = TRUE)
summary(fit2, fit.measures = TRUE, standardized = TRUE)
modindices(fit2, sort = TRUE, minimum.value = 10)
#using minimum.value = 10 filters out small, possibly noise-driven suggestions



# Add the correlations between variables
sym <- df_completed[, -(c(12))]
sym <- as.data.frame(scale(sym[, 2:11]))
model3 <- '
Hunger_index =~ child_stunting + undernourishment + child_wasting +
                child_mortality + food_security + gdp_per_capita + 
                economic_instability + poverty +
                political_instability + unemployment_rate 
undernourishment ~~ food_security
child_mortality ~~ poverty
food_security ~~ poverty
child_stunting ~~ child_wasting
child_stunting ~~ undernourishment
undernourishment ~~ child_mortality
undernourishment ~~    child_wasting
poverty ~~ gdp_per_capita
food_security ~~ gdp_per_capita
'
fit3 <- cfa(model3, data = sym, estimator = "MLR", std.lv = TRUE)
summary(fit3, fit.measures = TRUE, standardized = TRUE)
modindices(fit3, sort = TRUE, minimum.value = 10)
# Correlation between variables in the model:
#undernourishment ~~ food_security =0.88, child_mortality ~~ poverty = 0.8 
#food_security ~~ poverty = -0.7, child_stunting ~~ undernourishment = 0.59
#child_stunting ~~ child_wasting = 0.52, undernourishment ~~ child_mortality = 0.56
#undernourishment ~~ child_wasting = 0.25, poverty ~~ gdp_per_capita = -0.56
#food_security ~~ gdp_per_capita = 0.64, undernourishment ~~ gdp_per_capita = -0.5

# score of hunger index
scores <- lavPredict(fit3)
head(scores)
scores <- as.data.frame(scores)
summary(scores)
scores$Hunger_index<- (scores$Hunger_index - min(scores$Hunger_index)) / 
  (max(scores$Hunger_index) - min(scores$Hunger_index)) * 100
summary(scores$Hunger_index)
hist(scores, 
     main = "Distribution of Hunger Index Scores",
     xlab = "Hunger Index Score",
     col = "skyblue",
     breaks = 20)
variance_hunger_index <- var(scores)
variance_hunger_index

# Path analysis diagram
semPaths(fit3, 
         what = "std", 
         layout = "circle", 
         edge.label.cex = 1.1, 
         sizeMan = 7, 
         sizeLat = 8, 
         nCharNodes = 0, 
         title = FALSE)


### Developed Hunger index scores map ###
library(ggplot2)
library(dplyr)
library(maps)
library(readr)
Index_data <- cbind(scores, df_completed) 
world_map <- map_data("world")
map_Hunger_Index <- left_join(world_map, Index_data, by = c("region" = "country"))
ggplot(map_Hunger_Index, aes(x = long, y = lat, group = group, fill = Hunger_index)) +
  geom_polygon(color = "black") +
  coord_fixed(ratio = 1.1) +
  scale_fill_gradientn(
    colors = c("darkgreen", "yellowgreen", "orange", "red", "darkred"),
    na.value = "gray90",
    name = "Hunger index"
  ) +
  theme_minimal() +
  labs(title = "Develobed Global Hunger Index") +
  theme(legend.position="right")

### GHI map ###
library(dplyr)
library(ggplot2)
library(maps)
library(readxl)

# Load original scores
original_scores <- read_excel("GHI_SCORES.xlsx")
# Clean country names
original_scores$Country <- tolower(trimws(original_scores$Country))
# Load world map data and clean region names
world_map <- map_data("world")
world_map$region <- tolower(world_map$region)
# Join the map data with the original_scores data
map_GHI <- left_join(world_map, original_scores, by = c("region" = "Country"))
# Plot the original GHI map
ggplot(map_GHI, aes(x = long, y = lat, group = group, fill = GHI_score)) +
  geom_polygon(color = "black") +
  coord_fixed(1.3) +
  scale_fill_gradientn(
    colors = c("darkgreen", "yellowgreen", "orange", "red", "darkred"),
    na.value = "gray90",
    name = "GHI Score"
  ) +
  theme_minimal() +
  labs(title = "Global Hunger Index by Country") +
  theme(legend.position = "right")

################################################################################
library(readxl)
original_scores <- read_excel("GHI_SCORES.xlsx")
GHI_Scores <- read.csv("hunger_index_scores_with_countries.csv")
GHI_Scores
names(original_scores)
names(GHI_Scores)
original_scores$country <- trimws(tolower(original_scores$Country))
GHI_Scores$country <- trimws(tolower(GHI_Scores$country))
final_scores <- merge(
  GHI_Scores,
  original_scores[, c("country", "GHI_score")],
  by = "country",
  all.x = TRUE
)

################################################################################
## Indices comparison ##
final_scores <- read_excel("hunger_index_with_original.xlsx")
head(final_scores)
summary(final_scores)
final_scores$GHI_score <- as.numeric(final_scores$GHI_score)

# Compare means, medians, sd
mean(final_scores$hunger_index_score)
mean(final_scores$GHI_score, na.rm = TRUE)

sd(final_scores$GHI_score, na.rm = TRUE)
sd(final_scores$hunger_index_score)


#Ranking
final_scores$rank_GHI <- rank(final_scores$GHI_score, na.last = "keep", ties.method = "min")
final_scores$rank_new_index <- rank(final_scores$hunger_index_score, na.last = "keep", ties.method = "min")
final_scores$Rank_Difference <- final_scores$rank_new_index - final_scores$rank_GHI
final_scores$Abs_Rank_Difference <- abs(final_scores$Rank_Difference)
final_scores <- final_scores[order(final_scores$Rank_Difference), ]
final_scores <- final_scores[order(final_scores$Abs_Rank_Difference, decreasing = TRUE, na.last = TRUE), ]

#Ranking
head(final_scores[, c("country", "GHI_score", "rank_GHI", "hunger_index_score", "rank_new_index")], 135)

head(final_scores[order(final_scores$rank_new_index), c("country", "GHI_score", "rank_GHI", "hunger_index_score", "rank_new_index")], 12)
cor(final_scores$GHI_score, final_scores$hunger_index_score, use = "complete.obs")

plot(final_scores$GHI_score, final_scores$hunger_index_score,
     xlab = "Original GHI Score", ylab = "New Hunger Index Score",
     main = "Correlation between GHI and New Index",
     pch = 19, col = "darkred")
abline(lm(hunger_index_score ~ GHI_score, data = final_scores), col = "red")

# Histogram comparison using ggplot2
library(ggplot2)
library(reshape2)
final_scores$original_index_scaled <- scale(final_scores$GHI_score)
final_scores$developed_index_scaled <- scale(final_scores$hunger_index_score)
summary(final_scores$original_index_scaled)
summary(final_scores$developed_index_scaled)
final_scores$original_index_scaled <- as.numeric(final_scores$original_index_scaled)
final_scores$developed_index_scaled <- as.numeric(final_scores$developed_index_scaled)
final_long <- melt(
  final_scores[, c("country", "original_index_scaled", "developed_index_scaled")],
  id.vars = "country",
  variable.name = "index_type",
  value.name = "value"
)
final_long <- melt(
  final_scores[, c("country", "original_index_scaled", "developed_index_scaled")],
  id.vars = "country",
  variable.name = "variable",
  value.name = "value"
)
install.packages("BlandAltmanLeh")
library(BlandAltmanLeh)
bland.altman.plot(final_scores$original_index_scaled, final_scores$developed_index_scaled)

###############################
model <- lm(developed_index_scaled ~ original_index_scaled, data = final_scores)
summary(model)

# Scatter plot with regression line
ggplot(final_scores, aes(x = original_index_scaled, y = developed_index_scaled)) +
  geom_point(color = "steelblue") +
  geom_smooth(method = "lm", se = FALSE, color = "darkred") +
  labs(title = "Regression: Developed vs GHI (Scaled)", x = "GHI Score (Scaled)", y = "Developed Index (Scaled)")


library(ggplot2)
library(dplyr)
library(tidyr)

# Filter out missing GHI values
final_scores_clean <- final_scores %>%
  filter(!is.na(GHI_score))

# Reshape to long format
final_scores_scaled <- final_scores_clean %>%
  mutate(hunger_index_score = (hunger_index_score - min(hunger_index_score, na.rm = TRUE)) / 
           (max(hunger_index_score, na.rm = TRUE) - min(hunger_index_score, na.rm = TRUE)) * 100)
long_data <- final_scores_scaled %>%
  select(GHI_score, hunger_index_score) %>%
  rename(`Original GHI` = GHI_score,
         `Developed Index` = hunger_index_score) %>%
  pivot_longer(cols = everything(), names_to = "Index_Type", values_to = "Score")
ggplot(long_data, aes(x = Score, fill = Index_Type)) +
  geom_histogram(bins = 30, color = "white", alpha = 0.8, position = "identity") +
  facet_wrap(~ Index_Type, scales = "free") +
  scale_fill_manual(values = c("Original GHI" = "#E69F00", "Developed Index" = "#56B4E9")) +
  theme_minimal() +
  labs(title = "Distribution of Global Hunger Index vs. Developed Global Hunger Index",
       x = "Index Score (0–100)",
       y = "Number of Countries") +
  theme(legend.position = "none")
cor(final_scores$GHI_score, final_scores$hunger_index_score, use = "complete.obs", method = "pearson")
cor(final_scores$GHI_score, final_scores$hunger_index_score, use = "complete.obs", method = "spearman")


library(ggplot2)

# Prepare data
bland_data <- final_scores %>%
  filter(!is.na(GHI_score) & !is.na(hunger_index_score)) %>%
  mutate(average = (GHI_score + hunger_index_score) / 2,
         difference = hunger_index_score - GHI_score)

# Plot
ggplot(bland_data, aes(x = average, y = difference)) +
  geom_point(alpha = 0.7) +
  geom_hline(yintercept = mean(bland_data$difference), color = "blue", linetype = "dashed") +
  geom_hline(yintercept = mean(bland_data$difference) + 1.96 * sd(bland_data$difference), color = "red", linetype = "dotted") +
  geom_hline(yintercept = mean(bland_data$difference) - 1.96 * sd(bland_data$difference), color = "red", linetype = "dotted") +
  theme_minimal() +
  labs(title = "Bland–Altman Plot: GHI vs. Developed Hunger Index",
       x = "Average of GHI and Developed Index",
       y = "Difference (Developed Index - GHI)")

# Load necessary library
library(ggplot2)
# Create the updated data frame
rank_data <- data.frame(
  Country = c("Uzbekistan", "Serbia", "Montenegro", "Oman", "Tunisia", "Malawi", "Algeria",
              "Suriname", "Colombia", "Brazil", "Mexico", "Guyana", "Mauritius", "Turkmenistan",
              "Georgia", "Belarus", "Ethiopia", "Armenia", "Saudi Arabia", "Ghana", "Romania"),
  DGHI_rank = c(51, 40, 38, 19, 60, 121, 61, 29, 53, 58, 56, 22, 37, 26, 25, 24, 125, 45, 15, 87, 21),
  GHI_rank = c(1, 1, 1, 51, 29, 93, 35, 55, 28, 33, 31, 47, 62, 50, 1, 1, 102, 23, 37, 66, 1),
  Rank_difference = c(50, 39, 37, -32, 31, 28, 26, -26, 25, 25, 25, -25, -25, -24, 24, 23, 23, 22, -22, 21, 20)
)
# Sort data by Rank difference for plotting
rank_data <- rank_data[order(rank_data$Rank_difference, decreasing = TRUE), ]
# Create the bar plot
ggplot(rank_data, aes(x = reorder(Country, Rank_difference), y = Rank_difference)) +
  geom_bar(stat = "identity", fill = "saddlebrown") +
  coord_flip() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  labs(
    title = "Rank Difference Between DGHI and GHI",
    x = "Country",
    y = "DGHI Rank - GHI Rank"
  ) +
  theme_minimal()


# Comparison between Distribution of indices using histogram
#check normality
shapiro.test(final_scores$GHI_score)
shapiro.test(final_scores$hunger_index_score)
qqnorm(final_scores$GHI_score)
qqline(final_scores$GHI_score)

qqnorm(final_scores$hunger_index_score)
qqline(final_scores$hunger_index_score)
#Wilcoxon signed-rank test 
paired_data <- na.omit(data.frame(final_scores$GHI_score, final_scores$hunger_index_score))
wilcox.test(paired_data$final_scores.GHI_score, paired_data$final_scores.hunger_index_score, paired = TRUE)


#########################Egypt######################################
# Radar Chart for Egypt
#إزاي مصر بتؤدي في كل مكون من مكونات المؤشر.
install.packages("fmsb")
library(fmsb)
egypt_data <- df_completed[df_completed$country == "Egypt", ]
print(egypt_data)
egypt_vars <- egypt_data[, c("child_stunting", "undernourishment", "child_wasting",
                             "child_mortality", "food_security", "gdp_per_capita",
                             "economic_instability", "poverty", 
                             "political_instability", "unemployment_rate")]
radar_data <- rbind(
  apply(df_completed[, names(egypt_vars)], 2, max, na.rm = TRUE),
  apply(df_completed[, names(egypt_vars)], 2, min, na.rm = TRUE),
  egypt_vars
)
radar_data <- as.data.frame(radar_data)
radarchart(radar_data,
           axistype = 1,
           pcol = "darkolivegreen4",
           pfcol = adjustcolor("darkolivegreen1", alpha.f = 0.5),
           plwd = 3,
           cglcol = "grey", cglty = 1, axislabcol = "grey",
           vlcex = 0.8,
           title = "Radar Chart of Hunger Indicators in Egypt")

#Line Chart
library(ggplot2)
library(tidyr)
egypt_trend <- data.frame(
  Version = c("GHI", "DGHI"),
  Score = c(13.2, 37.82901)
)
ggplot(egypt_trend, aes(x = Version, y = Score, group = 1)) +
  geom_line(color = "#0072B2", size = 1.5) +
  geom_point(size = 4, color = "#D55E00") +
  labs(title = "Hunger Index in Egypt: Original vs Developed",
       x = "",
       y = "Hunger Index Score",
       caption = "Original GHI vs Developed Index (0–100 scale)") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text = element_text(size = 12),
    axis.title.y = element_text(size = 13)
  )

#Bar Chart
library(ggplot2)
arab_countries <- c("egypt", "saudi arabia", "jordan", "lebanon", "syria", "iraq", 
                    "sudan", "yemen", "algeria", "morocco", "tunisia", "libya", 
                    "oman", "qatar", "united arab emirates", "kuwait", "bahrain", "mauritania", "comoros")
arab_df <- final_scores[ final_scores$country %in% arab_countries, c("country", "hunger_index_score")]
arab_df$country <- factor(arab_df$country, levels = arab_df$country[order(arab_df$hunger_index_score)])
ggplot(arab_df, aes(x = country, y = hunger_index_score, fill = country == "egypt")) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = c("TRUE" = "darkolivegreen2", "FALSE" = "darkolivegreen4"), guide = "none") +
  coord_flip() +
  labs(
    title = "Developed Hunger Index Across Arab Countries",
    x = "",
    y = "Hunger Index Score (0–100)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
    axis.text = element_text(size = 11),
    axis.title.y = element_text(size = 12)
  )

#Heatmap
egypt_data <- df_completed[df_completed$country == "Egypt", ]
egypt_indicators <- egypt_data[, c("child_stunting", "undernourishment", "child_wasting", 
                                   "child_mortality", "unemployment_rate", "food_security", 
                                   "political_instability", "poverty", "economic_instability", 
                                   "gdp_per_capita", "agricultural_production")]
scaled_df <- as.data.frame(scale(df_completed[, names(egypt_indicators)],
                                 center = apply(df_completed[, names(egypt_indicators)], 2, min, na.rm = TRUE),
                                 scale = apply(df_completed[, names(egypt_indicators)], 2, function(x) max(x, na.rm = TRUE) - min(x, na.rm = TRUE))))
egypt_scaled <- scaled_df[df_completed$country == "Egypt", ]
library(tidyr)
library(dplyr)
egypt_long <- egypt_scaled %>%
  pivot_longer(cols = everything(), names_to = "Indicator", values_to = "Value")
library(ggplot2)
ggplot(egypt_long, aes(x = "", y = Indicator, fill = Value)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(Value, 2)), color = "black") +
  scale_fill_gradient(low = "#F1EEF6", high = "darkolivegreen4") +
  labs(title = "Standardized Hunger-Related Indicators in Egypt (0–1 Scale)",
       x = "", y = "Indicator") +
  theme_minimal() +
  theme(axis.text.x = element_blank(),
        plot.title = element_text(hjust = 0.5))

#Bar Chart
library(ggplot2)
ggplot(egypt_long, aes(x = reorder(Indicator, Value), y = Value)) +
  geom_bar(stat = "identity", fill = "darkolivegreen4") +
  coord_flip() +
  labs(title = "Contribution of Hunger Components in Egypt (Scaled 0–1)",
       x = "Indicator",
       y = "Scaled Value (0–1)") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text = element_text(size = 11)
  )

# We prepare a table with Egypt's indicators + the global or Arab average.
vars <- c("child_stunting", "undernourishment", "child_wasting", 
          "child_mortality", "unemployment_rate", "food_security", 
          "political_instability", "poverty", "economic_instability", 
          "gdp_per_capita", "agricultural_production")
egypt <- df_completed[df_completed$country == "Egypt", vars]
global_means <- sapply(df_completed[, vars], mean, na.rm = TRUE)
df_compare <- data.frame(
  Indicator = vars,
  Egypt = as.numeric(egypt[1, ]),
  Global_Avg = global_means
)
df_compare$Direction <- ifelse(df_compare$Egypt > df_compare$Global_Avg, "↑", "↓")
library(knitr)
kable(df_compare, caption = "Egypt's Hunger Indicators vs Global Average")

