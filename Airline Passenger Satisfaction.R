install.packages("tidyverse")
install.packages("dplyr")
install.packages("ggplot2")
install.packages("tidyr")
install.packages("lattice")
install.packages("caTools")
install.packages("e1071")
install.packages("caret")
install.packages("magrittr")
install.packages("rpart.plot")
install.packages("rpart")
install.packages("stats")


library(rpart.plot)
library(tidyverse)
library(dplyr)
library(ggplot2)
library(tidyr)
library(lattice)
library(caTools)
library(e1071)
library(caret)
library(stats)



  # (A) (((((((((((DATA RRE-PROCESSING))))))))))) #

#01--- LOAD DATA TO A DATA FRAME --------#

data <- read.csv("C:\\Users\\Joshu\\Desktop\\Software Engineering\\My University\\YEAR_02\\SEMESTER - 01\\R\\DataSet\\Datasets for R\\Airline Passenger Satisfaction.csv")
data <- as.data.frame(data)
#02--- EXPLORATORY DATA ANALYSIS  [ EDA ]-----
library(skimr)
skim(data)

head(data)
summary(data)
str(data)

#SEPERATE THE NUMARIC AND CATEGORIC
numeric_vars <- data %>% select(where(is.numeric))
categorical_vars <- data %>% select(where(is.character))
logical_vars <- data %>% select(where(is.logical))

numeric_vars
categorical_vars
logical_vars

data_types <- sapply(data, typeof)
data_types


#NO OF ROWS AND COLUMNS 
dim(data)

#03--- HANDLING MISSING VALUES ---#
#TOTAL MISSING VALUES 
sum(is.na(data))
colSums(is.na(data))
sum(is.na(data$Arrival.Delay.in.Minutes))

#DEALING WITH MISSING VALUE WITH IS MEAN 
library(caret)
data$Arrival.Delay.in.Minutes <- ifelse(
                                      is.na(data$Arrival.Delay.in.Minutes), 
                                      median (data$Arrival.Delay.in.Minutes, na.rm = TRUE),
                                      data$Arrival.Delay.in.Minutes)

sum(is.na(data$Arrival.Delay.in.Minutes))

# 04--- HANDLING OUTLIERS ----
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

#05.DATA TRANSFORMATION
#Unique values
table(data$satisfaction)
table(data$Gender)
table(data$Type.of.Travel)
table(data$Customer.Type)
table(data$Class)

#-----LABEL ENCODING-------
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

data$satisfaction <- factor(data$satisfaction, levels = c("1", "2"), labels = c("0", "1"))
data$satisfaction[is.na(data$satisfaction)] <- 0

#AFTER ENCODING
table(data$satisfaction)
table(data$Gender)
table(data$Type.of.Travel)
table(data$Customer.Type)
table(data$Class)

data$Gender <- as.numeric(data$Gender)
data$Customer.Type <- as.numeric(data$Customer.Type)
data$Type.of.Travel  <- as.numeric(data$Type.of.Travel )
data$Class <- as.numeric(data$Class)
data$satisfaction <- as.numeric(data$satisfaction)

str(data)

#-------ANALYSIS AND PLOTS-------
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

#-----HEAT MAP (CO-ORELATION) ------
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
#-------MODELLING---------
#DATA SPLIT TRAIN AND TEST
# Set seed for reproducibility
set.seed(123)

# Split the data into training and testing sets (70% training, 30% testing)
split <- sample.split(data$satisfaction, SplitRatio = 0.7)

#TRAIN and TEST
train_data <- subset(data, split == TRUE)
head(train_data)
test_data <- subset(data, split == FALSE)
head(test_data)


# feature scalling \ normalization
train_scale <-scale(train_data[, 3:25])
test_scale <-scale(test_data[, 3:25])

head(train_scale)
str(train_scale)


dim(training)
dim(testing)


str(data)
table(data$satisfaction)
factor(data$satisfaction)


#   01---LOGISTIC MODELLING------
lg_model <- glm(satisfaction ~  Gender + Customer.Type + Age + Type.of.Travel
                + Class + Flight.Distance + Inflight.wifi.service 
                + Departure.Arrival.time.convenient + Ease.of.Online.booking 
                + Gate.location + Food.and.drink + Online.boarding + Seat.comfort 
                + Inflight.entertainment + On.board.service + Leg.room.service 
                + Baggage.handling + Checkin.service + Inflight.service + Cleanliness 
                + Departure.Delay.in.Minutes + Arrival.Delay.in.Minutes,
                data = train_data, family = "binomial")

summary(lg_model)

# Predict probabilities on the testing data
predictions <- predict(lg_model, newdata = test_data, type = "response") 
predictions

table(test_data$satisfaction)

predicted_class <- ifelse(predictions > 0.5, "satisfied", "dissatisfied")
head(predicted_class)

#CONFUSION MATRIX
confusion_matrix <- table(test_data$satisfaction, predicted_class)
confusion_matrix

# Total number of predictions
total_predictions <- sum(confusion_matrix)

# Calculate True Positives, True Negatives, False Positives, and False Negatives
tp <- confusion_matrix[2, 2]  # Satisfied predicted, Satisfied actual (assuming no False Negatives)
tn <- confusion_matrix[1, 1]  # Dissatisfied predicted, Dissatisfied actual
fp <- confusion_matrix[1, 2]  # Dissatisfied predicted, Satisfied actual (False Positives)
fn <- confusion_matrix[2, 1]  # Satisfied predicted, Dissatisfied actual (False Negatives - assuming 0 here)

# Accuracy
accuracy <- (tp + tn) / total_predictions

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

#  02.-----KNN MODELLING------                   

# feature scalling \ normalization
head(data)
train_scale <-scale(train_data[, 3:25])
test_scale <-scale(test_data[, 3:25])

head(train_scale)
head(test_scale)


#fitting KNN
library(class)
clasifier_knn <- knn(train = train_scale,
                     test = test_scale,
                     cl = train_data$statisfaction,
                     k = 1)
clasifier_knn

sum(is.na(train_scale))

#confusion Matrix
confusion_matrix <- table(train_data$statisfaction, clasifier_knn)
confusion_matrix

# Model Evaluation - Choosing K 
# Calculate out of Sample error 
misClassError <- mean(classifier_knn != test_cl$Species) 
print(paste('Accuracy =', 1-misClassError)) 

# K = 3 
classifier_knn <- knn(train = train_scale, 
                      test = test_scale, 
                      cl = train_cl$Species, 
                      k = 3) 
misClassError <- mean(classifier_knn != test_cl$Species) 
print(paste('Accuracy =', 1-misClassError)) 

# K = 5 
classifier_knn <- knn(train = train_scale, 
                      test = test_scale, 
                      cl = train_cl$Species, 
                      k = 5) 
misClassError <- mean(classifier_knn != test_cl$Species) 
print(paste('Accuracy =', 1-misClassError)) 

# K = 7 
classifier_knn <- knn(train = train_scale, 
                      test = test_scale, 
                      cl = train_cl$Species, 
                      k = 7) 
misClassError <- mean(classifier_knn != test_cl$Species) 
print(paste('Accuracy =', 1-misClassError)) 

# K = 15 
classifier_knn <- knn(train = train_scale, 
                      test = test_scale, 
                      cl = train_cl$Species, 
                      k = 15) 
misClassError <- mean(classifier_knn != test_cl$Species) 
print(paste('Accuracy =', 1-misClassError)) 

# K = 19 
classifier_knn <- knn(train = train_scale, 
                      test = test_scale, 
                      cl = train_cl$Species, 
                      k = 19) 
misClassError <- mean(classifier_knn != test_cl$Species) 
print(paste('Accuracy =', 1-misClassError))

library(ggplot2)

# Data preparation
k_values <- c(1, 3, 5, 7, 15, 19)

# Calculate accuracy for each k value
accuracy_values <- sapply(k_values, function(k) {
  classifier_knn <- knn(train = train_scale, 
                        test = test_scale, 
                        cl = train_cl$Species, 
                        k = k)
  1 - mean(classifier_knn != test_cl$Species)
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



# 03.-----DECISION TREE MODELLING---------

# Fitting Decision Tree Classification 
# to the Training set
# install.packages('rpart')
library(rpart)
tree = rpart(formula = satisfaction ~  Gender + Customer.Type + Age + Type.of.Travel
             + Class + Flight.Distance + Inflight.wifi.service 
             + Departure.Arrival.time.convenient + Ease.of.Online.booking 
             + Gate.location + Food.and.drink + Online.boarding + Seat.comfort 
             + Inflight.entertainment + On.board.service + Leg.room.service 
             + Baggage.handling + Checkin.service + Inflight.service + Cleanliness 
             + Departure.Delay.in.Minutes + Arrival.Delay.in.Minutes,
             data = data.frame(train_scale),
             type = "class")

# Predicting the Test set results
tree_predict = predict(tree, 
                 newdata = test_scale, 
                 type = 'class')

# Making the Confusion Matrix
cm_tree = table(test_set$satisfaction, tree_predict)














