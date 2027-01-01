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
