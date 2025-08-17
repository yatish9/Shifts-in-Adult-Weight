library(tidyverse)
library(readr)

data <- read_csv("C:/Users/keert/Downloads/weight.csv")

# Explore the first few rows of the dataset
head(data)

# Check the structure of the dataset
str(data)

# Summary statistics
summary(data)

# Check for missing values
colSums(is.na(data))

# Visualize the distribution of key variables
ggplot(data, aes(x = SE)) +
  geom_histogram(binwidth = 1) +
  labs(title = "Histogram of SE", x = "SE", y = "Frequency")


# Removing missing values
data_clean <- na.omit(data)

# Handling outliers
Q1 <- quantile(data_clean$SE, 0.25)
Q3 <- quantile(data_clean$SE, 0.75)
IQR <- Q3 - Q1
data_clean <- data_clean %>%
  filter(SE >= (Q1 - 1.5 * IQR) & SE <= (Q3 + 1.5 * IQR))

# Transforming data (e.g., log transformation)
data_clean$SE <- log(data_clean$SE + 1)


# Histogram
ggplot(data_clean, aes(x = SE)) +
  geom_histogram(bins = 30) +
  labs(title = "Histogram of SE", x = "SE", y = "Frequency")

# Boxplot
ggplot(data_clean, aes(y = SE)) +
  geom_boxplot() +
  labs(title = "Boxplot of SE", y = "SE")

ggplot(data, aes(x = AGE)) + 
  geom_bar() +
  labs(title = "Bar Chart of Age Group", x = "Age Group", y = "Frequency")


# Scatterplot
ggplot(data_clean, aes(x = SE, y = ESTIMATE)) +
  geom_point() +
  labs(title = "Scatterplot of SE vs. ESTIMATE", x = "SE", y = "ESTIMATE")

# Correlation
cor(data_clean$SE, data_clean$SE)

# Linear regression
lm_model <- lm(ESTIMATE ~ SE, data = data_clean)
summary(lm_model)



library(tm)
library(wordcloud)

# Text cleaning
corpus <- Corpus(VectorSource(data_clean$PANEL))
corpus <- tm_map(corpus, content_transformer(tolower))
corpus <- tm_map(corpus, removePunctuation)
corpus <- tm_map(corpus, removeWords, stopwords("en"))

# Create word cloud
wordcloud(corpus, max.words = 100, random.order = FALSE)

