# working directory
setwd('/Users/smoneysmooth/Documents/R ')

# get directory
getwd()

# read shoppers data csv
read.csv("ShoppersData.csv", header = T, sep = ",")

# set csv to vector
shoppers.data <- read.csv("ShoppersData.csv", header = T, sep = ",")

# top of data
head(shoppers.data)

# bottom of data
tail(shoppers.data)

# what is the data? length of time & number of transactions, and amount spent per transaction
# type of data is: interval continuous 
# Histogram, Scatter Plot

#a range of time spent on the websites
max(shoppers.data$TimeInMins) - min(shoppers.data$TimeInMins)
#a middle time on the website
median(shoppers.data$TimeInMins)
#a avg time on the website
mean(shoppers.data$TimeInMins)
#a sd time on the website
sd(shoppers.data$TimeInMins)

#a plot creation
hist(shoppers.data$TimeInMins)

#a x and y labels
hist(shoppers.data$TimeInMins, xlab = "Minutes", ylab = "Number of Customers")

#a y limit
hist(shoppers.data$TimeInMins, xlab = "Minutes", ylab = "Number of Customers", ylim = c(0, 20))

#a histogram label
hist(shoppers.data$TimeInMins, xlab = "Minutes", ylab = "Number of Customers", ylim = c(0, 20), main = "Time Shoppers Spend")

#a scatter plot
plot(shoppers.data$TimeInMins, shoppers.data$PagesViewed)

#a x and y labers
plot(shoppers.data$TimeInMins, shoppers.data$PagesViewed, xlab = "Minutes", ylab = "Pages Viewed")

#a plot name and color
plot(shoppers.data$TimeInMins, shoppers.data$PagesViewed, xlab = "Minutes", ylab = "Pages Viewed", main = "Time Shoppers Spend", col = rainbow(50))

#a x and y limits
plot(shoppers.data$TimeInMins, shoppers.data$PagesViewed, xlab = "Minutes", ylab = "Pages Viewed", main = "Time Shoppers Spend", col = rainbow(4), xlim = c(0,40), ylim = c(0,15))

#a plot creation for money spent 
hist(shoppers.data$AmountSpentInDollars)

#a x and y labels
hist(shoppers.data$AmountSpentInDollars, xlab = "Dollars Spent", ylab = "Number of Customers")

#a x and y limit
hist(shoppers.data$AmountSpentInDollars, xlab = "Dollars Spent", ylab = "Number of Customers", ylim = c(0, 15), xlim = c(0, 200))

#a histogram label
hist(shoppers.data$AmountSpentInDollars, xlab = "Dollars Spent", ylab = "Number of Customers", ylim = c(0, 15), xlim = c(0, 200), main = "Amount Spent Per Customer")

#a median
median(shoppers.data$AmountSpentInDollars)

#b what is the data? frequency of transactions(Bar Chart), the total dollars spent(Scatterplot), and the mean amount spent for each day of the week(bar graph)
#b type of data is: interval continious 

#b frequency of transactions(Bar Chart)
day.count <- table(factor(shoppers.data$Day, levels = day.order))
day.order <- c("Sun","Mon","Tue","Wed","Thu","Fri","Sat")

barplot(day.count)

#b x labels
barplot(day.count, ylab = "Number Of Orders", xlab = "Days of the Week")

#b title and color
barplot(day.count, ylab = "Number Of Orders", xlab = "Days of the Week", main = "Daily Order Totals", col = "steelblue")

#b ylim increase
barplot(day.count, ylim = c(0, 15) ,ylab = "Number Of Orders", xlab = "Days of the Week", main = "Daily Order Totals", col = "steelblue")


#b Computes the frequency of customers accessed the website on each day of the week
cust.week.count <- aggregate(shoppers.data$AmountSpentInDollars, by = list(shoppers.data$Day), FUN = length)
cust.week.count

# Computes the total number of Dollars spent by all the customers
# on each day of the week
cust.week.sum <- aggregate(shoppers.data$AmountSpentInDollars, by = list(shoppers.data$Day), FUN = sum) 
cust.week.sum

cust.week.sum$Group.1 <- factor(cust.week.sum$Group.1, levels = day.order)

#b sort the days chronologically
cust.week.sum <- cust.week.sum[order(cust.week.sum$Group.1), ]
print(cust.week.sum)

#b barplot for money spent per day.
barplot(cust.week.sum$x, names.arg = cust.week.sum$Group.1)

#b add x and y label
barplot(cust.week.sum$x, names.arg = cust.week.sum$Group.1, ylab = "Amount Spent", xlab = "Day of the Week")

#b increase ylim, add title, and color
barplot(cust.week.sum$x, names.arg = cust.week.sum$Group.1, ylab = "Amount Spent", xlab = "Day of the Week", ylim = c(0,1000), main = "Amount Spent Per Day", col = rainbow((7)))

#Computes the total Mean Dollars spent by all the customers on each day of the week
cust.week.mean <- aggregate(shoppers.data$AmountSpentInDollars, by = list(shoppers.data$Day), FUN = mean)
cust.week.mean

# avg
mean(shoppers.data$AmountSpentInDollars)

# mean histogram
hist(shoppers.data$AmountSpentInDollars, main="Distribution of Spending", xlab="Dollars Spent", col="lightgray")
# Adds the mean line
abline(v = mean(shoppers.data$AmountSpentInDollars), col="red", lwd=3, lty=2) 

# test
#b 1. Calculate the MEAN spent for each day
daily_means <- aggregate(AmountSpentInDollars ~ Day, data = shoppers.data, FUN = mean)

#b 2. Ensure chronological order (Sun -> Sat)
daily_means$Day <- factor(daily_means$Day, levels = day.order)
daily_means <- daily_means[order(daily_means$Day), ]

#b 3. Create the Bar Plot of the Means
#b Saving the plot to 'bp' allows us to position text elements precisely later
bp <- barplot(daily_means$AmountSpentInDollars, names.arg = daily_means$Day, main = "Average Amount Spent Daily", xlab = "Day of the Week", ylab = "Mean Spending", ylim = c(0, max(daily_means$AmountSpentInDollars) * 1.2), col = "blue")

#b 4. Calculate the GLOBAL mean (the average across all days combined)
global_mean <- mean(shoppers.data$AmountSpentInDollars)

#b 5. Add a dashed benchmark line across the plot at the global average
abline(h = global_mean, col = "red", lwd = 2, lty = 2)

#c calculate frequency of transaction per browser
browser.freq <- aggregate(AmountSpentInDollars ~ Browser, data = shoppers.data, FUN = length)
names(browser.freq)[2] <- "Frequency"
print(browser.freq)

#c calculate total spent per browser
browser.total <- aggregate(AmountSpentInDollars ~ Browser, data = shoppers.data, FUN = sum)
names(browser.total)[2] <- "TotalSpent"
print(browser.total)

#c calculate mean spent per browser
browser.mean <- aggregate(AmountSpentInDollars ~ Browser, data = shoppers.data, FUN = mean)
names(browser.mean)[2] <- "MeanSpent"
print(browser.mean)

browser.summery <- merge(browser.freq, browser.total, by = "Browser")
browser.summery <- merge(browser.summery, browser.mean, by = "Browser")
print(browser.summery)
summary(browser.summery)

#d create a scatterplot to show time spent and money spent  
plot(shoppers.data$TimeInMins, shoppers.data$AmountSpentInDollars, main = "Time Vs Money Spent on Websites",xlab = "Time Spent on Website (Minutes)", ylab = "Amount Spent ($)")

#d add colors and extend the x & y axis
plot(shoppers.data$TimeInMins, shoppers.data$AmountSpentInDollars, main = "Time Vs Money Spent on Websites",xlab = "Time Spent on Website (Minutes)", ylab = "Amount Spent ($)", pch = 19, col = "darkblue", ylim = c(0,150), xlim = c(0,40))

#e create a scatterplot showing the number of pages viewed and amount spent
plot(shoppers.data$PagesViewed, shoppers.data$AmountSpentInDollars, main = "Amount Spent Vs Pages Viewed on Websites")

#e add axis labels and color
plot(shoppers.data$PagesViewed, shoppers.data$AmountSpentInDollars, main = "Amount Spent Vs Pages Viewed on Websites", xlab = "Pages Viewed", ylab = "Amount Spent", ylim = c(0,200), xlim = c(0,10), col = "blue")

#e show the correlation
cor(shoppers.data$PagesViewed, shoppers.data$AmountSpentInDollars)

#e show the covarience
cov(shoppers.data$PagesViewed, shoppers.data$AmountSpentInDollars)

#f create scatterplot to show time spent and pages viewed
plot(shoppers.data$PagesViewed, shoppers.data$TimeInMins, main = "Time Spent Vs Pages Viewed on Websites")

#f add labels, color, and update ylim
plot(shoppers.data$PagesViewed, shoppers.data$TimeInMins, main = "Time Spent Vs Pages Viewed on Websites", ylab = "Time Spent", xlab = "Pages Viewed", col = "green", ylim = c(0,35), pch = 19)

#f show the correlation
cor(shoppers.data$PagesViewed, shoppers.data$TimeInMins)

#f show the covarience
cov(shoppers.data$PagesViewed, shoppers.data$TimeInMins)
