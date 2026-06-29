# load libraries
library(tidyverse)

# working directory
setwd('/Users/smoneysmooth/Documents/R ')

# get directory
getwd()

# read vital and billing data csv
read.csv("VitalInfoAssignment.csv", header = T, sep = ",")
read.csv("BillingInfoAssignment.csv", header = T, sep = ",")

# assign vector
vital.data <- read.csv("VitalInfoAssignment.csv", header = T, sep = ",")
billing.data <- read.csv("BillingInfoAssignment.csv", header = T, sep = ",")

# look at both dataset column names
print(names(billing.data))
print(names(vital.data))





# A Perform Inner Join
# Inner Join
merged_inner_data <- inner_join(
  vital.data, 
  billing.data, 
  by = c("First" = "FirstName", "Last" = "LastName")
)

# data check
sapply(merged_inner_data, class)





# B Perform Outer Join
# Outer Join
merged_outer_data <- full_join(
  vital.data, 
  billing.data, 
  by = c("First" = "FirstName", "Last" = "LastName")
)
View(merged_outer_data)

# data check
sapply(merged_outer_data, class)

# Transform the Inner Joined Dataset dates
merged_inner_data$Date <- as.Date(merged_inner_data$Date, format = "%m/%d/%y")

# Transform the Outer Joined Dataset dates
merged_outer_data$Date <- as.Date(merged_outer_data$Date, format = "%m/%d/%y")

merged_inner_data
merged_outer_data

# join clean up
merged_inner_clean <- merged_inner_data %>%
  mutate(across(where(is.character), ~ replace_na(., "Not Available")))

merged_outer_clean <- merged_outer_data %>%
  mutate(across(where(is.character), ~ replace_na(., "Not Available")))




# C Filter insurance starting with characters "Se"
se_insurance_patients <- merged_inner_clean %>%
  filter(str_starts(Insurance, "Se"))
se_insurance_patients


class(merged_inner_clean$SystolicBP)

# D Calculate the combined mean of diastolic and systolic blood pressure. 
mean_systolic  <- mean(merged_inner_clean$SystolicBP, na.rm = TRUE)
mean_diastolic <- mean(merged_inner_clean$DiastolicBP, na.rm = TRUE)

# compute mean
mean_systolic
mean_diastolic




# E Delete the very last row of your merged dataset without hard-coding the row index number.
merged_minus_last <- merged_inner_data[-nrow(merged_inner_data), ] 

# before deletion
merged_inner_clean

# after deletion
merged_minus_last




# F Extract Years into a new column "YearVisited"
merged_with_year <- merged_minus_last %>%
  mutate(YearVisited = format(Date, "%y"))

# Check column
merged_with_year
merged_inner_clean




# G Sort by ChargesInDollars in descending order
sorted_data <- merged_with_year %>%
  arrange(desc(ChargesInDollars))

# data check
sorted_data

# H Find unique insurance types
unique_insurers <- unique(sorted_data$Insurance)

# data check
unique_insurers




# I Class, Dimension, Type, and Structure 

# Dimension
dim(sorted_data)

# Class & Structure 
str(sorted_data)

# Type
sapply(sorted_data, typeof)




# J Create Calculated Field "ChargesPerVisit"
calculated_charges <- sorted_data %>%
  mutate(ChargesPerVisit = ChargesInDollars / PriorVisits)

# data check
calculated_charges
78/81




# K Delete columns 'PriorVisits' and 'Opinion' without hard-coded numbers
final_data <- calculated_charges %>%
  select(-one_of(c("PriorVisits", "Opinion")))

# data check
final_data
