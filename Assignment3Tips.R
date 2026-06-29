# working directory
setwd('/Users/smoneysmooth/Documents/R ')

# get directory
getwd()

# read shoppers data csv
read.csv("HealthCareData.csv", header = T, sep = ",")

# variable
med.data <- read.csv("HealthCareData.csv", header = T, sep = ",")

# date work
class(med.data)
class(med.data$Date)
typeof(med.data$Date)

# change date to a date type
as.Date(med.data$Date, format = "%m/%d/%y")

# store date as formatted
med.data$Date.formatted <- as.Date(med.data$Date, format = "%m/%d/%y")

med.data

class(med.data$Date.formatted)
typeof(med.data$Date.formatted)

# time between first and second visit
med.data$Date.formatted[2] - med.data$Date.formatted[1]

# find average bloodpressue of patients. Use "rowMeans" function
rowMeans(med.data$SysBloodPressure), med.data$DiaBloodPressure

# must be in a matrix
bind.data <- cbind(med.data$SysBloodPressure, med.data$DiaBloodPressure)
head(bind.data)

class(bind.data)

# store avg bp
med.data$ave.Bp <- rowMeans(bind.data)
med.data$ave.Bp
med.data

age <- c(23.5, 24.5, 25.9)
class(age)

no.visits <- c(12,13,14)
class(no.visits)

# lets make it an int
no.visits <- c(12L, 13L, 14L)
class(no.visits)

#name vector
name <- c("sam", "john")
name
class(name)


# read billing and vital data
read.csv("coreBillingData.csv", header = T, sep = ",")
billing.data <-read.csv("coreBillingData.csv", header = T, sep = ",")

read.csv("vitaldatasubset.csv", header = T, sep = ",")
vital.sub <-read.csv("vitaldatasubset.csv", header = T, sep = ",")

# Left outer join
left.outer <- merge(med.data, vital.sub, by = "ID", all.x = TRUE)
left.outer

# right outer join
right.outer <- merge(med.data, vital.sub, by = "ID", all.y = TRUE)
right.outer

# inner join
inner.join <- merge(med.data, vital.sub, by = "ID", all = FALSE)
inner.join

# flow control
nrow(med.data)

# create new column called label.values
med.data$label.values <- rep("No Data", nrow(med.data))
med.data

if(med.data$ChargesInDollars[1] > 50) {med.data$label.values[1] <- "High Maintenance"} else {med.data$label.values[1] <- "Low Maintenance"}

med.data





















