
dataset <- read.csv("C:/Users/Asus/Desktop/Data Science/DS-Group(08)-Dataset.csv",header=TRUE,sep=",")
dataset


duplicated(dataset[ , -1])
sum(duplicated(dataset[ , -1]))
dataset <- dataset[!duplicated(dataset[ , -1]), ]
sum(duplicated(dataset[ , -1]))
dataset$index <- 1:nrow(dataset)



num_duration <- as.numeric(dataset$duration)
num_days_left <- as.numeric(dataset$days_left)
num_price <- as.numeric(dataset$price)
dataset$duration <- ifelse(!is.na(num_duration) & num_duration >= 0, num_duration, NA)
dataset$days_left <- ifelse(!is.na(num_days_left) & num_days_left >= 0, num_days_left, NA)
dataset$price <- ifelse(!is.na(num_price) & num_price >= 0, num_price, NA)

stops <- unique(dataset$stops)
classes <- unique(dataset$class)
valid_stops <- stops[ !(stops %in% c("one1", "two_or_more 32", "zero0")) ]
valid_stops
valid_class <- classes[ !is.na(classes) & !(classes %in% c("Eeconomy", "Businesss", "Economyy", "NA", "Busineess", "Econommy")) ]
valid_class

dataset$stops[!(dataset$stops %in% valid_stops)]  <- NA
dataset$class[!(dataset$class %in% valid_class)] <- NA




colSums(is.na(dataset))
library(naniar)
gg_miss_var(dataset)
vis_miss(dataset)




get_mode <- function(v) {
  v <- na.omit(v)
  uniqv <- unique(v)
  freq <- tabulate(match(v, uniqv))
  modes <- uniqv[freq == max(freq)]
  return(modes[1])
}
mode_class <- get_mode(dataset$class)
mode_class
mode_airline <- get_mode(dataset$airline)
mode_airline
mode_departure_time <- get_mode(dataset$departure_time)
mode_departure_time
mode_stops<- get_mode(dataset$stops)
mode_stops

mean_days_left <-ceiling(mean(dataset$days_left, na.rm = TRUE))
mean_days_left
mean_duration <- mean(dataset$duration, na.rm = TRUE)
mean_duration
mean_price <-mean(dataset$price, na.rm = TRUE)
mean_price

dataset$stops[is.na(dataset$stops)] <- mode_stops
dataset$class[is.na(dataset$class)] <- mode_class
dataset$airline[is.na(dataset$airline)] <- mode_airline
dataset$departure_time[is.na(dataset$departure_time)] <- mode_departure_time

dataset$duration[is.na(dataset$duration)] <- mean_duration
dataset$days_left[is.na(dataset$days_left)] <- mean_days_left
dataset$price[is.na(dataset$price)] <- mean_price

colSums(is.na(dataset))





Q1_price <- quantile(dataset$price, 0.25)
Q3_price <- quantile(dataset$price, 0.75)
IQR_price <- Q3_price - Q1_price
lower_price <- Q1_price - 1.5 * IQR_price
upper_price <- Q3_price + 1.5 * IQR_price
price_outliers <- dataset$price[dataset$price < lower_price | dataset$price > upper_price]
price_outliers

Q1_duration <- quantile(dataset$duration, 0.25)
Q3_duration <- quantile(dataset$duration, 0.75)
IQR_duration <- Q3_duration - Q1_duration
lower_duration <- Q1_duration - 1.5 * IQR_duration
upper_duration <- Q3_duration + 1.5 * IQR_duration
duration_outliers <- dataset$duration[dataset$duration < lower_duration | dataset$duration > upper_duration]
duration_outliers

median(dataset$price)
median(dataset$duration)
dataset$price[dataset$price %in% price_outliers] <- median(dataset$price)
dataset$duration[dataset$duration %in% duration_outliers] <- median(dataset$duration)




dataset$duration_cat <- ifelse(dataset$duration <= 5, "Short", ifelse(dataset$duration <= 15, "Medium", "Long"))
table(dataset$duration, dataset$duration_cat)
dataset$class_num <- ifelse(dataset$class == "Economy", 0, 1)
table(dataset$class, dataset$class_num)





library(dplyr)
filter(dataset, dataset$price > 10000)
filter(dataset, dataset$duration < 10)
filter(dataset, dataset$days_left <= 20)
filter(dataset, dataset$class == "Economy")




dataset$duration_norm  <- (dataset$duration - min(dataset$duration)) / (max(dataset$duration) - min(dataset$duration))
dataset$duration_norm
dataset$days_left_norm <- (dataset$days_left - min(dataset$days_left)) / (max(dataset$days_left) - min(dataset$days_left))
dataset$days_left_norm

dataset





set.seed(123)
train_index <- sample(1:nrow(dataset), size = 0.8 * nrow(dataset))

train_data <- dataset[train_index, ]
test_data <- dataset[-train_index, ]

nrow(train_data)
nrow(test_data)





mean_economy <- mean(dataset$price[dataset$class == "Economy"])
mean_economy
mean_business <- mean(dataset$price[dataset$class == "Business"])
mean_business





economy_price <- dataset$price[dataset$class == "Economy"]
business_price <- dataset$price[dataset$class == "Business"]
IQR(economy_price, na.rm = TRUE)
IQR(business_price, na.rm = TRUE)

sd(economy_price, na.rm = TRUE)
sd(business_price, na.rm = TRUE)

var(economy_price, na.rm = TRUE)
var(business_price, na.rm = TRUE)

range(economy_price, na.rm = TRUE)
range(business_price, na.rm = TRUE)





library(dplyr)
result <- dataset %>%
  group_by(class) %>%
  summarise(
    mean_price = mean(price),
    sd_price = sd(price),
    iqr_price = IQR(price),
    mean_duration = mean(duration),
    sd_duration = sd(duration)
  )
print(result)

summary(dataset$price[dataset$class == "Economy"])
summary(dataset$price[dataset$class == "Business"])

summary(dataset$duration[dataset$class == "Economy"])
summary(dataset$duration[dataset$class == "Business"])

mean(dataset$price[dataset$class == "Economy"])
mean(dataset$price[dataset$class == "Business"])

sd(dataset$price[dataset$class == "Economy"])
sd(dataset$price[dataset$class == "Business"])

IQR(dataset$price[dataset$class == "Economy"])
IQR(dataset$price[dataset$class == "Business"])




