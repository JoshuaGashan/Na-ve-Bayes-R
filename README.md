# Airline Passenger Satisfaction Prediction ✈️

This project implements a complete Data Science pipeline in **R** to analyze and predict airline passenger satisfaction. It covers everything from data cleaning and outlier handling to building predictive models like Logistic Regression, KNN, and Decision Trees.

## 📋 Table of Contents
* [Required Libraries](#required-libraries)
* [Project Workflow](#project-workflow)
* [Data Preprocessing](#data-preprocessing)
* [Exploratory Data Analysis](#exploratory-data-analysis)
* [Machine Learning Models](#machine-learning-models)
* [How to Run](#how-to-run)

---

## 🛠 Required Libraries

The following R packages are required to execute the script:

* **Data Manipulation:** `tidyverse`, `dplyr`, `tidyr`, `magrittr`
* **Visualization:** `ggplot2`, `lattice`, `ggcorrplot`, `plotly`, `heatmaply`
* **Machine Learning:** `caret`, `caTools`, `e1071`, `class`, `rpart`, `rpart.plot`
* **EDA:** `skimr`

---

## 🔄 Project Workflow

### 1. Data Cleaning & Preprocessing
* **Missing Values:** Handled via Median Imputation for the `Arrival.Delay.in.Minutes` column.
* **Outlier Detection:** Used Boxplots to identify extreme values.
* **Outlier Treatment:** Applied the IQR (Interquartile Range) method to cap outliers in `Flight.Distance`, `Delay` times, and `Checkin.service`.
* **Feature Engineering:** Created a `Total_Service_Score` by calculating the row-wise mean of all service-related ratings.
* **Label Encoding:** Converted categorical text (Gender, Customer Type, Travel Type, Class, and Satisfaction) into numerical factors.



### 2. Exploratory Data Analysis (EDA)
* **Correlation Matrix:** Calculated relationships between variables using Pearson correlation.
* **Heatmaps:** Generated both static and interactive heatmaps to visualize feature dependencies.
* **Distributions:** Analyzed satisfaction levels using Pie Charts and Bar Plots.

### 3. Predictive Modeling
The project evaluates the performance of three classification algorithms:

| Model | Approach |
| :--- | :--- |
| **Logistic Regression** | Predicts the probability of satisfaction using a binomial link function. |
| **K-Nearest Neighbors (KNN)** | Classifies passengers based on feature similarity (optimized through multiple K-values). |
| **Decision Tree** | Uses the `rpart` algorithm to create a tree-based classification logic. |

---

## 🚀 How to Run

1.  **Clone the Repository** or download the `.R` script.
2.  **Update Data Path:** Change the file path in the `read.csv()` function to point to your local version of the `Airline Passenger Satisfaction.csv` file.
    ```R
    data <- read.csv("YOUR_FILE_PATH_HERE.csv")
    ```
3.  **Install Dependencies:** Run the `install.packages()` section at the top of the script.
4.  **Execute:** Run the script to generate visualizations, correlation matrices, and model accuracy reports.

---

## 📊 Evaluation Metrics
The script outputs:
* **Confusion Matrices** for each model.
* **Accuracy, Precision, and Recall** scores.
* **KNN Accuracy Plot** showing the performance of different $K$ values.



---
**Author:** Joshua (Software Engineering Student)  
**Date:** 2026
