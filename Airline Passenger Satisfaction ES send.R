# Load Library
library(rpart)
library(rpart.plot)
library(tidyverse)
library(dplyr)
library(lattice)
library(caTools)
library(e1071)
library(caret)
library(stats)
library(randomForest)
library(class)
library(skimr)




  #  (((((((((((CLASSIFICATION MODELLING))))))))))) #

# 01----LOAD DATA TO A DATA FRAME --------

data <- read.csv("C:\\Users\\Joshu\\Desktop\\Software Engineering\\My University\\YEAR_02\\SEMESTER - 01\\R\\DataSet\\Datasets for R\\Airline Passenger Satisfaction.csv")
head(data)
tail(data)


# 02----EXPLORATORY DATA ANALYSIS  [ EDA ]-----
skim(data)

# Summary
summary(data)

# displaying the column names 
variable_names <- names(data) 
print(variable_names) 

# VARIABLE NAMES OF THE NUMARIC, CATEGORIC AND FACTOR
numeric_vars <- data %>% select(where(is.numeric))
categorical_vars <- data %>% select(where(is.character))
logical_vars <- data %>% select(where(is.logical))
factor_vars <- data %>% select(where(is.factor))

names(numeric_vars)
names(categorical_vars)
names(logical_vars)
names(factor_vars)

#NO OF ROWS AND COLUMNS 
dim(data)

#TOTAL MISSING VALUES 
sum(is.na(data))
colSums(is.na(data))
sum(is.na(data$Arrival.Delay.in.Minutes))

# Mean Imputation
data$Arrival.Delay.in.Minutes [is.na(data$Arrival.Delay.in.Minutes)] <- mean(data$Arrival.Delay.in.Minutes, na.rm = TRUE)
# cHECK IMPUTATION
sum(is.na(data$Arrival.Delay.in.Minutes))

# 04----HANDLING OUTLIERS ----
# 4.1 BoxPlot Method
# outliers = FALSE 14
boxplot( data$On.board.service, data$Ease.of.Online.booking, data$Inflight.wifi.service,
        data$Departure.Arrival.time.convenient, data$Gate.location, data$Food.and.drink,
        data$Online.boarding, data$Seat.comfort, data$Inflight.entertainment,data$Cleanliness,
        data$Leg.room.service,data$Baggage.handling, data$Inflight.service)
boxplot(data$Age)

#Boxplot only with "numeric_vars"
boxplot(numeric_vars)

#outliers = TRUE 04
boxplot(data$Flight.Distance, data$Departure.Delay.in.Minutes, data$Arrival.Delay.in.Minutes,
        data$Checkin.service)
           
#4.2 DETECT AND REMOVE OUTLIERS <- REPLACE WITH ITS MEAN
# 01.Flight.Distance
q1 <- quantile(data$Flight.Distance, 0.25)
q3 <- quantile(data$Flight.Distance, 0.75)
iqr <- q3 - q1
a <- (q3 + 1.5 * iqr)
print(a)#3739
data$Flight.Distance[data$Flight.Distance > 3739 ] <- mean(data$Flight.Distance)

hist(data$Flight.Distance)
boxplot(data$Flight.Distance)
summary(data$Flight.Distance)

#02.Departure.Delay.in.Minutes
q1 <- quantile(data$Departure.Delay.in.Minutes, 0.25)
q3 <- quantile(data$Departure.Delay.in.Minutes, 0.75)
iqr <- q3 - q1
b <- (q3 + 1.5 * iqr)
print(b)#30
data$Departure.Delay.in.Minutes[data$Departure.Delay.in.Minutes > 30] <- mean(data$Departure.Delay.in.Minutes)

hist(data$Departure.Delay.in.Minutes)
boxplot(data$Departure.Delay.in.Minutes)
summary(data$Departure.Delay.in.Minutes)

#03.Arrival.Delay.in.Minutes
q1 <- quantile(data$Arrival.Delay.in.Minutes, 0.25)
q3 <- quantile(data$Arrival.Delay.in.Minutes, 0.75)
iqr <- q3 - q1
c <- (q3 + 1.5 * iqr)
print(c)#32.5
data$Arrival.Delay.in.Minutes[data$Arrival.Delay.in.Minutes > 32.5] <- mean(data$Arrival.Delay.in.Minutes)

hist(data$Arrival.Delay.in.Minutes)
boxplot(data$Arrival.Delay.in.Minutes)
summary(data$Arrival.Delay.in.Minutes)

#04.Checkin.service
q1 <- quantile(data$Checkin.service, 0.25)
q3 <- quantile(data$Checkin.service, 0.75)
iqr <- q3 - q1
d <- (q1 - 1.5 * iqr)
print(d)#1.5
data$Checkin.service[data$Checkin.service < 1.5] <- mean(data$Checkin.service)

hist(data$Checkin.service)
boxplot(data$Checkin.service)
summary(data$Checkin.service)

#BOXPLOT AFTER REMOVE OUTLIER
boxplot(data$Flight.Distance, data$Departure.Delay.in.Minutes, data$Arrival.Delay.in.Minutes,
        data$Checkin.service)

str(data)
dim(data)

# OUTLIER REMOVAL USING FOR LOOP!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

# Define the columns for which you want to calculate the bounds 
columns <- c("Flight.Distance", "eparture.Delay.in.Minutes", "Arrival.Delay.in.Minutes","Checkin.service") 

# Define the threshold for outliers 
outlier_threshold <- 1.5 

# Create empty vectors to store the lower and upper bounds 
lower_bounds <- c() 
upper_bounds <- c() 

# Calculate the IQR and bounds for each column using a for loop 
for (column in columns) { 
  column_iqr <- IQR(data[[column]]) 
  column_lower_bound <- quantile(data[[column]], 0.25) - outlier_threshold * column_iqr 
  column_upper_bound <- quantile(data[[column]], 0.75) + outlier_threshold * column_iqr 
  
  # Replace outliers with mean (excluding outliers)
  data[, column] <- ifelse(data[[column]] < column_lower_bound | data[[column]] > column_upper_bound,
                           mean(data[[column]][!data[[column]] %in% c(column_lower_bound, column_upper_bound)]),
                           data[[column]])
  
  lower_bounds <- c(lower_bounds, column_lower_bound) 
  upper_bounds <- c(upper_bounds, column_upper_bound) 
} 

# remove outliers for each column using a for loop 
for (i in 1:length(columns)) { 
  column <- columns[i] 
  lower_bound <- lower_bounds[i] 
  upper_bound <- upper_bounds[i] 
  
  data <- data[data[[column]] >= lower_bound & data[[column]] <= upper_bound, ] 
} 

# Create a combined box plot 
boxplot_data <- data[, columns, drop = FALSE] 
boxplot(boxplot_data, names = columns, main = "Box Plot of Numerical Columns")


#05.DATA TRANSFORMATION
#Unique values
table(data$satisfaction)
table(data$Gender)
table(data$Type.of.Travel)
table(data$Customer.Type)
table(data$Class)

# 05----LABEL ENCODING-------
#dummy <- dummyVars(" ~ .", data=data)
#data <- data.frame(predict(dummy, newdata=data))
#head(data)
#str(data)

#GENDER 
#MALE <- 1
#FEMALE <- 2
data$Gender <- factor ( data$Gender , levels = c("Female", "Male"),
                        labels = c( 2 , 1 ))

#Type.of.Travel
#Business travel <- 1
#Personal Travel <- 2
data$Type.of.Travel <- factor(data$Type.of.Travel , levels = c("Business travel", "Personal Travel"),
                              labels = c(1 , 2))

#Customer.Type
#Loyal Customer <- 1
#disloyal Customer <- 2
data$Customer.Type <- factor ( data$Customer.Type , levels = c("Loyal Customer", "disloyal Customer"),
                               labels = c(1, 2))

#Class
#Business <- 1
#Eco <- 2
#Eco Plus <- 3
data$Class <- factor(data$Class, levels = c("Business","Eco Plus" , "Eco"),
                     labels = c(1, 2, 3))

#satisfaction
#neutral or dissatisfied <- 0
#satisfied <- 1
data$satisfaction <- factor(data$satisfaction, levels = c("neutral or dissatisfied", "satisfied"),
                            labels = c(0,1))
data$satisfaction <- model.matrix(~satisfaction -1, data = data)

#AFTER ENCODING
table(data$satisfaction)
table(data$Gender)
table(data$Type.of.Travel)
table(data$Customer.Type)
table(data$Class)

# Numaric for KNN
data$Gender <- as.numeric(data$Gender)
data$Customer.Type <- as.numeric(data$Customer.Type)
data$Type.of.Travel  <- as.numeric(data$Type.of.Travel )
data$Class <- as.numeric(data$Class)
data$satisfaction <- as.numeric(data$satisfaction)

str(data)

# 06----ANALYSIS AND PLOTS-------
plot(data$Gender, data$satisfaction )
plot(data$Type.of.Travel, data$satisfaction )
((((((((((((((((((((((((((((((((((((((((((()))))))))))))))))))))))))))))))))))))))))))
service_features = c('Inflight.wifi.service', 'Departure.Arrival.time.convenient', 'Ease.of.Online.booking', 
                     'Gate.location', 'Food.and.drink', 'Online.boarding', 'Seat.comfort', 
                     'Inflight.entertainment', 'On.board.service', 'Leg.room.service', 
                     'Baggage.handling', 'Checkin.service', 'Inflight.service', 'Cleanliness')

# Create the "Total Service Score" feature by averaging the values of the listed service features
data$Total_Service_Score <- rowMeans(data[service_features])

# Display the "Total Service Score" feature first few rows to verify
head(data$Total_Service_Score)


# Pie chart for "Satisfaction"
library(ggplot2)

# Assuming your data frame is named df
labels <- c('satisfied', 'neutral or dissatisfied')
sizes <- c(sum(df$satisfaction == "satisfied"), sum(df$satisfaction == "neutral or dissatisfied"))

# Calculate percentages
total <- sum(sizes)
percentages <- round(sizes / total * 100, 1)

# Create the pie chart
pie_df <- data.frame(labels, sizes, percentages)
pie <- ggplot(pie_df, aes(x = "", y = sizes, fill = labels)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +
  geom_text(aes(label = paste0(labels, ": ", percentages, "%")), position = position_stack(vjust = 0.5)) +
  labs(title = "Pie Chart for Satisfaction", fill = "") +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5),  # Center align title
    legend.position = "bottom",  # Place legend at the bottom
    legend.text.align = 0.5  # Center align legend
  )

# Display the plot
print(pie)

# Pie Chart from data frame with Appended Sample Sizes
mytable <- table(data$satisfaction)
lbls <- paste(names(mytable), "\n", mytable, sep="")
pie(mytable, labels = lbls,
    main="Pie Chart of Species\n (with sample sizes)")

levels(data$satisfaction)
# Sample data (assuming categorical variable "category")
data$category <- factor(data$category, 
                        levels = c("neutral or dissatisfied", "satisfied"),  # Original labels
                        labels = c(0, 1))  # Encoded labels
library(ggplot2)

ggplot(data, aes(x = category, y = value)) +  # Assuming "category" and "value" for plot
  geom_bar(stat = "identity") +  # Adjust geom type as needed
  labs(x = "neutral or dissatisfied", "satisfied",  # Use renamed factor levels
       y = "Value")


# Rename factor levels after encoding
levels(data$category) <- c("Original Level A", "Original Level B", "Original Level C")

ggplot(data,aes(x = Gender, y = satisfaction))+
  geom_bar


((((((((((((((((((((((((((((((((((((((((((()))))))))))))))))))))))))))))))))))))))))))
plot(data$Class, data$satisfaction )
plot( data$Food.and.drink,data$Inflight.service)

hist(data$Food.and.drink)
plot(data$Food.and.drink, data$Inflight.service)

hist(data$satisfaction)
plot(data$Ease.of.Online.booking, data$Type.of.Travel)
hist(data$Gender)
library(ggplot2)

ggplot(data,aes(x=Seat.comfort, y=Inflight.service))+
         geom_point()+
            labs(title="scatter plot of Food.and.drink vs Inflight.service",
                 x=data$Seat.comfort,
                 y=data$Inflight.service
               )

plot(data$Seat.comfort, data$Inflight.service )

hist(data$Class )
summary(data)
skim(data)
head(data)

#(((((((((1. Distribution of Customer Types)))))))))
# Count of Flight Classes (assuming a small number of classes)
class_counts <- table(data$Class)

# Pie Chart (if there are few class categories)
if (length(class_counts) <= 5) {
  ggplot(class_counts, aes(x = names(class_counts), y = value)) +
    geom_pie(fill = rainbow(length(class_counts))) +  # Customize slice colors
    labs(title = "Distribution of Flight Classes", label = paste("", names(class_counts), sep = ": "))
} else {
  print("Pie chart not recommended for many class categories.")
}

(((((((((((((((((((((((((((((((((((((((((((((((((())))))))))))))))))))))))))))))))))))))))))))))))))

# 07----HEAT MAP (CO-RELATION) ------
# create a correlation matrix of the data
#After encoding change the Factor datatypes as numaric
data$Gender <- as.numeric(data$Gender)
data$Customer.Type <- as.numeric(data$Customer.Type)
data$Type.of.Travel  <- as.numeric(data$Type.of.Travel )
data$Class <- as.numeric(data$Class)
data$satisfaction <- as.numeric(data$satisfaction)

str(data)
# rounding to 2 decimal places
corr_mat <- round(cor(data),2)  
head(corr_mat)
print(corr_mat)

# Find correlations with satisfaction
satisfaction_corr <- corr_mat[, "satisfaction"]
satisfaction_corr
pos_corr <- corr_mat[satisfaction_corr > 0]
print(pos_corr)
neg_corr <- corr_mat[satisfaction_corr < 0]
print(neg_corr)


# Install and load reshape2 package
library(reshape2)
# reduce the size of correlation matrix
melted_corr_mat <- melt(corr_mat)

# head(melted_corr_mat)

# plotting the correlation heatmap
library(ggplot2)
ggplot(data = melted_corr_mat, aes(x=Var1, y=Var2,
                                   fill=value)) + 
  geom_tile()

# Find positive correlations
positive_correlations <- which(corr_mat > 0, arr.ind = TRUE)

# Find negative correlations (excluding the diagonal where correlation is 1)
negative_correlations <- which(corr_mat < 0, arr.ind = TRUE)

# Print the results
cat("Positive correlations:\n")

print(positive_correlations)

cat("\nNegative correlations:\n")
print(negative_correlations)


# REORDER CORR MATRIX
# using corr coefficient as distance metric
dist <- as.dist((1-corr_mat)/2)

# hierarchical clustering the dist matrix
hc <- hclust(dist)
corr_mat <-corr_mat[hc$order, hc$order]

# reduce the size of correlation matrix
melted_corr_mat <- melt(corr_mat)

# With Value coorelation heatmap 
library(ggplot2)
ggplot(data = melted_corr_mat, aes(x=Var1, y=Var2, fill=value)) +
  geom_tile() +
  geom_text(aes(Var1, Var2, label = value), color = "black", size = 4, 
            hjust = 0.5, vjust = 0.5) 


# Load and install heatmaply package
install.packages("heatmaply")
library(heatmaply)

# plotting corr heatmap
heatmaply_cor(x = cor(data), xlab = "Features", 
              ylab = "Features", k_col = 2, k_row = 2)

#Correlation Heatmap using ggcorplot
# load and install ggcorplot
install.packages("ggcorplot")
library(ggcorrplot)

# plotting corr heatmap
ggcorrplot::ggcorrplot(cor(data))

#Plotting the lower triangle of the correlation heatmap
# plotting the corr heatmap
# replace NA with upper triangle matrix
corr_mat[upper.tri(corr_mat)] <- NA

# reduce the corr matrix
melted_corr_mat <- melt(corr_mat)

# plotting the corr heatmap
library(ggplot2)
ggplot(data = melted_corr_mat, aes(x=Var1,
                                   y=Var2, 
                                   fill=value)) + 
  geom_tile()

#Plotting the upper triangle of the correlation heatmap
# replace NA with lower triangle matrix
corr_mat[lower.tri(corr_mat)] <- NA

# reduce the corr matrix
melted_corr_mat <- melt(corr_mat)

# plotting the corr heatmap
# get the corr matrix
corr_mat <- round(cor(data),2)

# replace NA with lower triangle matrix
corr_mat[lower.tri(corr_mat)] <- NA

# reduce the corr matrix
melted_corr_mat <- melt(corr_mat)

# plotting the corr heatmap
library(ggplot2)
ggplot(data = melted_corr_mat, aes(x=Var1, y=Var2, 
                                   fill=value)) + 
  geom_tile()

#-----Creating an Interactive Correlation Heatmap
# install and load the plotly package
install.packages("ggcorplot")
install.packages("plotly")
library(plotly)
library(ggcorrplot)

# Install
if(!require(devtools)) install.packages("devtools")
devtools::install_github("kassambara/ggcorrplot")
# Loading
library(ggcorrplot)

# create corr matrix and
# corresponding p-value matrix
corr_mat <- round(cor(data),2)
p_mat <- cor_pmat(data)

# plotting the interactive corr heatmap
corr_mat <- ggcorrplot(
  corr_mat, hc.order = TRUE, type = "lower",
  outline.col = "white",
  p.mat = p_mat
)

ggplotly(corr_mat)


sessionInfo()
# 08----MODELLING---------
#DATA SPLIT TRAIN AND TEST

# Set seed for reproducibility
set.seed(123)

# Split the data into training and testing sets (70% training, 30% testing)
split <- sample.split(data, SplitRatio = 0.7)
# TRAIN 
train_data <- subset(data, split == TRUE)
head(train_data)
# TEST
test_data <- subset(data, split == FALSE)
head(test_data)

dim(train_data)
dim(test_data)


#   01------LOGISTIC MODELLING------
# EVERYTHING NEED TO BE ENCODED Y VARIABLE SHOULD BE BETWEEN 0 -> 1

lg_model <- glm(satisfaction ~ . ,
                data = train_data,
                family = "binomial")

summary(lg_model)
lg_model

# Predict probabilities on the testing data
predictions <- predict(lg_model, newdata = test_data, type = "response") 
predictions

table(test_data$satisfaction)

predicted_class <- ifelse(predictions > 0.5, "satisfied", "dissatisfied")
head(predicted_class)

#CONFUSION MATRIX
cm <- table(test_data$satisfaction, predicted_class)
cm

# Total number of predictions
total_predictions <- sum(cm)

# Calculate True Positives, True Negatives, False Positives, and False Negatives
tp <- cm[2, 2]  # Satisfied predicted, Satisfied actual (assuming no False Negatives)
tn <- cm[1, 1]  # Dissatisfied predicted, Dissatisfied actual
fp <- cm[1, 2]  # Dissatisfied predicted, Satisfied actual (False Positives)
fn <- cm[2, 1]  # Satisfied predicted, Dissatisfied actual (False Negatives - assuming 0 here)

# Accuracy
Accuracy <- sum(diag(cm))/sum(cm)
Accuracy

# Precision (for the "dissatisfied" class)
precision <- tp / (tp + fp)

# Recall (for the "dissatisfied" class)
recall <- tp / (tp + fn)  

# Print the results
cat("Accuracy:", accuracy, "\n")
cat("Precision (dissatisfied):", precision, "\n")
cat("Recall (dissatisfied):", recall, "\n")

ggplot(test_data, aes(x=Inflight.service, y=satisfaction))+
  geom_jitter(height=.05, alpha=.1)+
  geom_smooth(method = 'glm', 
              method.args = list(family = 'binomial') )

#   02.-----KNN MODELLING------  
# SHOULD CONSIDER THE SCALING DATA, ENCODING, MAKE ALL NUMARIC DATATYPE

# feature scalling \ normalization
# To scale all variable should be numaric 
train_scale <-scale(train_data[, 2:24])
test_scale <-scale(test_data[, 2:24])
head(train_scale)
str(train_scale)

#fitting KNN
knn1 <- knn(train = train_scale,
           test = test_scale,
           cl = train_data$satisfaction,
           k = 1)

knn1
summary(knn)

sum(is.na(train_scale))

#confusion Matrix
cm_knn1 <- table(test_data$satisfaction, knn1)
cm_knn1

# Model Evaluation - Choosing K 
# Calculate out of Sample error 
misClassError <- mean(knn != test_data$satisfaction) 
print(paste('Accuracy =', 1-misClassError)) 

# K = 3 
classifier_knn <- knn(train = train_scale, 
                      test = test_scale, 
                      cl = train_data$satisfaction, 
                      k = 3) 
misClassError <- mean(classifier_knn != test_data$satisfaction) 
print(paste('Accuracy =', 1-misClassError)) 

# K = 5 
classifier_knn <- knn(train = train_scale, 
                      test = test_scale, 
                      cl = train_data$satisfaction, 
                      k = 5) 
misClassError <- mean(classifier_knn != test_data$satisfaction) 
print(paste('Accuracy =', 1-misClassError)) 

# K = 7 
classifier_knn <- knn(train = train_scale, 
                      test = test_scale, 
                      cl = train_data$satisfaction, 
                      k = 7) 
misClassError <- mean(classifier_knn != test_data$satisfaction) 
print(paste('Accuracy =', 1-misClassError)) 

# K = 15 
classifier_knn <- knn(train = train_scale, 
                      test = test_scale, 
                      cl = train_data$satisfaction, 
                      k = 15) 
misClassError <- mean(classifier_knn != test_data$satisfaction) 
print(paste('Accuracy =', 1-misClassError)) 

# K = 19 
classifier_knn <- knn(train = train_scale, 
                      test = test_scale, 
                      cl = train_data$satisfaction, 
                      k = 19) 
misClassError <- mean(classifier_knn != test_data$satisfaction) 
print(paste('Accuracy =', 1-misClassError))

library(ggplot2)

# Data preparation
k_values <- c(1, 3, 5, 7, 15, 19)

# Calculate accuracy for each k value
accuracy_values <- sapply(k_values, function(k) {
  classifier_knn <- knn(train = train_scale, 
                        test = test_scale, 
                        cl = train_data$satisfaction, 
                        k = k)
  1 - mean(classifier_knn != test_data$satisfaction)
})

# Create a data frame for plotting
accuracy_data <- data.frame(K = k_values, Accuracy = accuracy_values)

# Plotting
ggplot(accuracy_data, aes(x = K, y = Accuracy)) +
  geom_line(color = "lightblue", size = 1) +
  geom_point(color = "lightgreen", size = 3) +
  labs(title = "Model Accuracy for Different K Values",
       x = "Number of Neighbors (K)",
       y = "Accuracy") +
  theme_minimal()



#   03.-----DECISION TREE MODELLING---------
# Not need of Encoding and scaling the dataset !!!!!!!!!!
# Our data frame has "satisfaction" as the target variable

#MODEL
tree <- rpart(satisfaction ~ ., 
              data = train_data, 
              method = "class")

model
summary(model)

# Prediction
predction <- predict(tree, 
                     newdata = test_data,
                     type = "class")
predction

# Confusion Matrix
cm <- table(predction, test_data$satisfaction )
cm
# Plot
rpart.plot(tree)

#   04.-----RANDOM FOREST MODELLING-------

# Should need to factorise the Target variable (satisfaction)!!!!!!!!!!!
data$satisfaction <- factor(data$satisfaction)
                            
# Setting seed 
set.seed(120)  
sum(is.na(data))

# Identify predictor and target variables based on your data
predictor_cols <- names(data)[1:(ncol(data) - 1)]  # All columns except the last (assumed target)
predictor_cols
target_var <- names(data)[ncol(data)]
target_var


forest <- randomForest(x = train_data[ -5],
                       y = train_data$satisfaction,
                       ntree = 500) 

forest
summary(forest)



# Predicting the Test set results 
forest_pred <- predict(forest, newdata = test_data[-5]) 
head(forest_pred)
# Confusion Matrix 
forest_cm <- table(test_data[, 5], forest_pred) 
forest_cm 

# Plotting model 
plot(forest) 

# Importance plot 
importance(forest) 

# Variable importance plot 
varImpPlot(forest) 






