#Traffic Pattern Analysis in Delhi Using Data Analytics
#1. Objective

#The objective of this project is to analyze traffic patterns in Delhi using real-world trip data.
#The analysis focuses on understanding how time of day, weather conditions, road type, and traffic density affect average vehicle speed.

#Key Questions Addressed

#How does traffic density impact average speed?
  
#Which time of day experiences the worst congestion?
  
#Does weather significantly affect traffic flow?
  
#Are highways consistently faster than inner or main roads?
  
#Why This Dataset Is Important

#Delhi is one of the most congested cities in India. Understanding traffic behavior:
  
# Helps in urban planning

#Improves traffic management

#Supports smart city initiatives

#Can guide route optimization and policy decisions

#Loading Libraries
library(tidyverse)
library(ggplot2)
library(corrplot)
library(caret)

# Load the dataset
traffic <- read.csv("C:/Users/Daksh Shah/Downloads/delhi_traffic_features.csv")

# View data
head(traffic)
dim(traffic)
str(traffic)

# Summary statistics
summary(traffic)

# Number of rows and columns
nrow(traffic)
ncol(traffic)

#Check missing Values
colSums(is.na(traffic))

traffic <- traffic %>%
  mutate(
    start_area = as.factor(start_area),
    end_area = as.factor(end_area),
    time_of_day = as.factor(time_of_day),
    day_of_week = as.factor(day_of_week),
    weather_condition = as.factor(weather_condition),
    traffic_density_level = as.factor(traffic_density_level),
    road_type = as.factor(road_type)
  )
#Outlier detection
boxplot(traffic$average_speed_kmph,
        main = "Outlier Detection: Average Speed",
        ylab = "Speed (kmph)",
        col = "lightblue")

#EDA
#Descriptive Statistics
mean(traffic$average_speed_kmph)
median(traffic$average_speed_kmph)
sd(traffic$average_speed_kmph)

#Univariate Analysis
ggplot(traffic, aes(x = traffic_density_level)) +
  geom_bar(fill = "steelblue") +
  labs(title = "Traffic Density Distribution",
       x = "Traffic Density",
       y = "Count")

#Histogram Average Speed
ggplot(traffic, aes(x = average_speed_kmph)) +
  geom_histogram(binwidth = 5, fill = "orange", color = "black") +
  labs(title = "Distribution of Average Speed",
       x = "Speed (kmph)",
       y = "Frequency")

#Bivariate Analysis
ggplot(traffic, aes(x = traffic_density_level, y = average_speed_kmph)) +
  geom_boxplot(fill = "lightgreen") +
  labs(title = "Traffic Density vs Average Speed",
       x = "Traffic Density",
       y = "Speed (kmph)")

#Time of day vs Speed
ggplot(traffic, aes(x = time_of_day, y = average_speed_kmph)) +
  geom_boxplot(fill = "lightpink") +
  labs(title = "Time of Day vs Average Speed",
       x = "Time of Day",
       y = "Speed (kmph)")

#Weather Conditions vs Speed
ggplot(traffic, aes(x = weather_condition, y = average_speed_kmph)) +
  geom_boxplot(fill = "lightyellow") +
  labs(title = "Weather Condition vs Speed",
       x = "Weather Condition",
       y = "Speed (kmph)")

#Scatter plot Distance vs speed 
ggplot(traffic, aes(x = distance_km, y = average_speed_kmph)) +
  geom_point(alpha = 0.5, color = "blue") +
  labs(title = "Distance vs Average Speed",
       x = "Distance (km)",
       y = "Speed (kmph)")

# Select numeric variables
num_data <- traffic %>%
  select(distance_km, average_speed_kmph)

# Correlation matrix
cor_matrix <- cor(num_data)

# Plot heatmap
corrplot(cor_matrix, method = "color", addCoef.col = "black")

#Insights Generation
aggregate(average_speed_kmph ~ traffic_density_level, data = traffic, mean)
aggregate(average_speed_kmph ~ time_of_day, data = traffic, mean)
aggregate(average_speed_kmph ~ weather_condition, data = traffic, mean)
aggregate(average_speed_kmph ~ road_type, data = traffic, mean)

#Predictive Analysis
#Linear Refression model
model <- lm(
  average_speed_kmph ~ distance_km + time_of_day +
    weather_condition + traffic_density_level + road_type,
  data = traffic
)

summary(model)


#Train Test split & model evaluation
set.seed(123)

n <- nrow(traffic)
train_index <- sample(seq_len(n), size = 0.8 * n)

train_data <- traffic[train_index, ]
test_data  <- traffic[-train_index, ]

model <- lm(
  average_speed_kmph ~ distance_km + time_of_day +
    weather_condition + traffic_density_level + road_type,
  data = train_data
)

summary(model)

pred <- predict(model, test_data)

rmse <- sqrt(mean((pred - test_data$average_speed_kmph)^2))
rmse

sst <- sum((test_data$average_speed_kmph -
              mean(test_data$average_speed_kmph))^2)

sse <- sum((test_data$average_speed_kmph - pred)^2)

r2 <- 1 - (sse / sst)
r2

