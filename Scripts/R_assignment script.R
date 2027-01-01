install.packages(c("rio", "car", "FSA", "effsize", "e1071"))
library(rio)
library(car)
library(FSA)
library(effsize)
library(e1071)

data <- import("Data/Raw/marketing_channel_dataset.csv")
dim(data)
str(data)
head(data)
library(tidyverse)
glimpse(data)
View(data)
# Package for visualizing and Understanding missing data
install.packages("naniar")
# Package To create table
install.packages("gtExtras")
library(naniar)
library(gtExtras)
miss_var_summary(data)%>%
  gt()%>%
  gt_theme_guardian() %>%
  tab_header(title="Missingness of variables")
library(dplyr)
# View the complete cases
data %>%
  select(Campaign_ID,Marketing_Channel,Region,Ad_Spend_BDT_Thousand,Monthly_Sales_BDT_Thousand,Conversion_Rate_Percent,Customer_Satisfaction_1to10) %>%
  filter(complete.cases(.))

#View the missing cases
data %>%
  select(Campaign_ID,Marketing_Channel,Region,Ad_Spend_BDT_Thousand,Monthly_Sales_BDT_Thousand,Conversion_Rate_Percent,Customer_Satisfaction_1to10) %>%
  filter(!complete.cases(.))
#Duplicates Handling
duplicated(data)
duplicated(data$Campaign_ID)
#Box plot
help("boxplot")
?boxplot
# Q4: Outlier detection (IQR method)
detect_outliers <- function(x) {
  q1 <- quantile(x, 0.25, na.rm = TRUE, names = FALSE)
  q3 <- quantile(x, 0.75, na.rm = TRUE, names = FALSE)
  iqr <- q3 - q1
  lower <- q1 - 1.5 * iqr
  upper <- q3 + 1.5 * iqr
  
  data.frame(
    Q1 = q1, Q3 = q3, IQR = iqr,
    Lower_Bound = lower, Upper_Bound = upper,
    Min = min(x, na.rm = TRUE),
    Max = max(x, na.rm = TRUE),
    Outlier_Count = sum(x < lower | x > upper, na.rm = TRUE)
  )
}

outlier_summary <- rbind(
  Monthly_Sales   = detect_outliers(data$Monthly_Sales_BDT_Thousand),
  Conversion_Rate = detect_outliers(data$Conversion_Rate_Percent)
)

round(outlier_summary, 3)

par(mfrow = c(1, 2))
boxplot(data$Monthly_Sales_BDT_Thousand,
        main = "Monthly Sales", ylab = "BDT thousand")
boxplot(data$Conversion_Rate_Percent,
        main = "Conversion Rate", ylab = "Percent")
par(mfrow = c(1, 1))
