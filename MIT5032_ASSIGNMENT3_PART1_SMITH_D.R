# load libraries
> library(tidyverse)

# working directory
setwd('/Users/smoneysmooth/Documents/R ')

# get directory
getwd()

# read chicago data csv
read.csv("CHI_listings_Sep2025.csv", header = T, sep = ",")

# assign vector
chi.data <-read.csv("CHI_listings_Sep2025.csv", header = T, sep = ",")

# verify data types
class(chi.data)
class(chi.data$license)

# total number of rows
nrow(chi.data)

# total number of neighborhoods
chi.data$host_neighbourhood

# Count unique neighborhoods
chi.data %>% 
  summarise(total_neighborhoods = n_distinct(host_neighbourhood))

# column names
colnames(chi.data)


## HYPOTHESIS ONE

# create occupancy rate column
chi.data <- chi.data %>%
  mutate(occupancy_rate = ((365 - availability_365) / 365) * 100)

# Verify
chi.data$occupancy_rate

# Create the boxplot comparing occupancy rates
ggplot(data = chi.data, aes(x = instant_bookable, y = occupancy_rate, fill = instant_bookable)) +
  geom_boxplot(alpha = 0.7, outlier.color = "tomato", outlier.alpha = 0.4) + scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 10)) + 
  scale_x_discrete(labels = c("f" = "Requires Approval", "t" = "Instant Book")) +
  labs(
    title = "Occupancy Rates: Instant Book vs. Host Approval",
    subtitle = "Testing if Instant Book listings have higher occupancy rates",
    x = "",
    y = "Estimated Occupancy Rate (%)"
  ) +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2") + # Gives it a clean, professional color palette
  theme(
    legend.position = "none", # Removes redundant legend since the X axis already labels the groups
    plot.title = element_text(face = "bold", size = 14),
    axis.title = element_text(face = "bold")
  )


## HYPOTHESIS TWO

# format dates
head(chi.data$last_review)
chi.data$last_review

# find the first date from last review
max(chi.data$last_review, na.rm = TRUE)

# calculate the correlation  
cor()

# calculate the days since that review occurred
chi.data <- chi.data %>%
  mutate(days_since_last_review = as.numeric(as.Date("2025-09-23") - as.Date(last_review)))
chi.data$days_since_last_review

# Calculate the correlation coefficient and p-value
correlation_test <- cor.test(chi.data$days_since_last_review, chi.data$occupancy_rate, use = "complete.obs")
correlation_test

# scatterplot with trendline
ggplot(data = chi.data, aes(x = days_since_last_review, y = occupancy_rate)) +
  geom_point(alpha = 0.2, color = "darkblue") + 
  geom_smooth(method = "lm", color = "red", se = FALSE) + 
  labs(
    title = "Occupancy Rate vs. Recency of Reviews",
    subtitle = "Testing if more recent review activity correlates to higher occupancy",
    x = "Days Since Last Review (Lower numbers = more recent)",
    y = "Estimated Occupancy Rate (%)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.title = element_text(face = "bold")
  )

# HYPOTHESIS 5
library(ggplot2)
library(dplyr)

# 1. Re-build the dataset with an explicit clean step
viz_data <- chi.data %>%
  mutate(clean_price = as.numeric(gsub("[\\$, ]", "", price))) %>% 
  filter(!is.na(clean_price)) %>% 
  mutate(ListingType = ifelse(minimum_nights < 30, "Short-Term (< 30 nights)", "Long-Term (>= 30 nights)"))

# 2. Plot using the brand new 'clean_price' column
ggplot(viz_data, aes(x = clean_price, fill = ListingType)) +
  geom_histogram(position = "identity", alpha = 0.5, binwidth = 15, color = "white", linewidth = 0.2) +
  coord_cartesian(xlim = c(0, 600)) + 
  scale_fill_manual(values = c("Short-Term (< 30 nights)" = "#3498db", "Long-Term (>= 30 nights)" = "#e67e22")) +
  labs(
    title = "Nightly Price Distribution Comparison",
    subtitle = "Dual Histogram: Short-Term vs. Long-Term Listings",
    x = "Nightly Price (USD)",
    y = "Count of Listings",
    fill = "Rental Type"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    plot.title = element_text(face = "bold", size = 14)
  )
