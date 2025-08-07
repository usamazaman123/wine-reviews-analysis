# Load Required Libraries
library(tidyverse)
library(tidytext)
library(tm)
library(wordcloud)
library(ggplot2)
library(RColorBrewer)
library(topicmodels)
library(reshape2)
library(widyr)
library(dplyr)
library(igraph)
library(ggraph)



# Load Dataset
df <- read.csv("Data/MS4S09_CW_Reviews.csv", stringsAsFactors = FALSE)
head(df)
colnames(df)
sapply(df, class)
#convert in strings to find the null values

df[df == ""] <- NA

colnames(df)[1] <- "id"
#find the missing values
missing_values <- sapply(df, function(x) sum(is.na(x)))
print(missing_values)


#drop the uneccessaory coloumn

df <- df %>% select(-region_2, -taster_name, -taster_twitter_handle, -designation)


print(colnames(df))

df$country[is.na(df$country)] <- "Unknown"

print(sum(is.na(df$country)))  # Should return 0


df$country[is.na(df$region_1)] <- "Unknown"
df$province[is.na(df$province)] <- "Unknown"

# Verify that there are no missing values left in 'country' and 'province'
print(sum(is.na(df$country)))  # Should return 0
print(sum(is.na(df$province))) # Should return 0

df$price[is.na(df$price)] <- mean(df$price, na.rm = TRUE)

print(sum(is.na(df$price)))


summary(df$price)


ggplot(df, aes(x = price)) +
  geom_histogram(binwidth = 50, fill = "lightblue", color = "black", alpha = 0.7) +
  labs(
    title = "Histogram of Prices After Imputation",
    x = "Price",
    y = "Frequency"
  ) +
  theme_minimal()


# Log-transform the price column (add 1 to avoid log(0))
df <- df %>% mutate(log_price = log(price + 1))

# Histogram for log-transformed prices
ggplot(df, aes(x = log_price)) +
  geom_histogram(binwidth = 0.1, fill = "lightblue", color = "black", alpha = 0.7) +
  labs(
    title = "Histogram of Log-Transformed Prices",
    x = "Log(Price + 1)",
    y = "Frequency"
  ) +
  theme_minimal()


# Histogram focusing on prices below 500
ggplot(df, aes(x = price)) +
  geom_histogram(binwidth = 20, fill = "lightblue", color = "black", alpha = 0.7) +
  scale_x_continuous(limits = c(0, 500), breaks = seq(0, 500, by = 50)) +
  labs(
    title = "Histogram of Prices (0-500 Range)",
    x = "Price",
    y = "Frequency"
  ) +
  theme_minimal()


ggplot(df, aes(x = price)) +
  geom_density(fill = "lightblue", alpha = 0.7, color = "black") +
  labs(
    title = "Density Plot of Wine Prices",
    x = "Price",
    y = "Density"
  ) +
  theme_minimal()


# Calculate IQR, lower, and upper bounds
iqr <- IQR(df$price, na.rm = TRUE)
q1 <- quantile(df$price, 0.25, na.rm = TRUE)  # First quartile (Q1)
q3 <- quantile(df$price, 0.75, na.rm = TRUE)  # Third quartile (Q3)
lower_bound <- q1 - 1.5 * iqr
upper_bound <- q3 + 1.5 * iqr

# Print the bounds
print(paste("Lower bound:", lower_bound))
print(paste("Upper bound:", upper_bound))

# Identify outliers
outliers <- df %>% filter(price < lower_bound | price > upper_bound)
print(paste("Number of outliers:", nrow(outliers)))

ggplot(df, aes(x = price)) +
  geom_histogram(binwidth = 50, fill = "lightblue", color = "black", alpha = 0.7) +
  geom_vline(xintercept = c(lower_bound, upper_bound), color = "red", linetype = "dashed") +
  labs(
    title = "Histogram of Wine Prices with Outlier Limits",
    x = "Price",
    y = "Count"
  ) +
  theme_minimal()

ggplot(df, aes(y = price)) +
  geom_boxplot(outlier.colour = "red", outlier.shape = 16, outlier.size = 2) +
  scale_y_continuous(limits = c(0, quantile(df$price, 0.95, na.rm = TRUE))) +
  labs(
    title = "Box Plot of Wine Prices (Zoomed In)",
    y = "Price"
  ) +
  theme_minimal()





# Tokenize and perform sentiment analysis on the title column
title_sentiment <- df %>%
  unnest_tokens(word, title) %>%
  inner_join(get_sentiments("bing"), by = "word") %>%
  group_by(id, sentiment) %>%   # Ensure grouping is correct
  summarise(n = n(), .groups = "drop") %>%  # Count occurrences
  pivot_wider(names_from = sentiment, values_from = n, values_fill = 0) %>%
  mutate(total_sentiment = positive - negative,
         title_sentiment = case_when(
           total_sentiment > 0 ~ "Positive",
           total_sentiment < 0 ~ "Negative",
           TRUE ~ "Neutral"
         ))

# Tokenize and perform sentiment analysis on the description column
description_sentiment <- df %>%
  unnest_tokens(word, description) %>%
  inner_join(get_sentiments("bing"), by = "word") %>%
  group_by(id, sentiment) %>%
  summarise(n = n(), .groups = "drop") %>%
  pivot_wider(names_from = sentiment, values_from = n, values_fill = 0) %>%
  mutate(total_sentiment = positive - negative,
         description_sentiment = case_when(
           total_sentiment > 0 ~ "Positive",
           total_sentiment < 0 ~ "Negative",
           TRUE ~ "Neutral"
         ))

df <- df %>%
  left_join(title_sentiment %>% select(id, title_sentiment), by = "id") %>%
  left_join(description_sentiment %>% select(id, description_sentiment), by = "id")

# Check if sentiment columns were added correctly
head(df %>% select(title, title_sentiment, description, description_sentiment))

# Create 4 Sentiment-Specific Visualizations

# Visualize title sentiment distribution
ggplot(df, aes(x = title_sentiment, fill = title_sentiment)) +
  geom_bar() +
  labs(title = "Sentiment Distribution in Titles", x = "Sentiment", y = "Count") +
  theme_minimal()
# Visualize description sentiment distribution
ggplot(df, aes(x = description_sentiment, fill = description_sentiment)) +
  geom_bar() +
  labs(title = "Sentiment Distribution in Descriptions", x = "Sentiment", y = "Count") +
  theme_minimal()



# Aggregate sentiment by country
country_sentiment <- df %>%
  group_by(country, description_sentiment) %>%
  summarise(count = n(), .groups = "drop")

# Visualization
ggplot(country_sentiment, aes(x = country, y = count, fill = description_sentiment)) +
  geom_col(position = "dodge") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  labs(title = "Sentiment Analysis by Country", x = "Country", y = "Number of Reviews")

# Filter for the top 10 varieties based on the total number of reviews
top_varieties <- df %>%
  count(variety, sort = TRUE) %>%
  top_n(10, n) %>%
  pull(variety)

# Filter data for top varieties
filtered_data <- df %>%
  filter(variety %in% top_varieties) %>%
  group_by(variety, description_sentiment) %>%
  summarise(count = n(), .groups = "drop")

# Plot sentiment by wine variety for the top 10 varieties
ggplot(filtered_data, aes(x = variety, y = count, fill = description_sentiment)) +
  geom_col(position = "dodge") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Sentiment Analysis by Top 10 Wine Varieties", 
       x = "Wine Variety", 
       y = "Number of Reviews")


# Define price categories
df <- df %>%
  mutate(price_category = case_when(
    price < 20 ~ "Budget",
    price >= 20 & price < 50 ~ "Mid-Range",
    price >= 50 & price < 100 ~ "Premium",
    price >= 100 ~ "Luxury"
  ))

# Aggregate sentiment by price category
price_sentiment <- df %>%
  group_by(price_category, description_sentiment) %>%
  summarise(count = n(), .groups = "drop")

# Visualization
ggplot(price_sentiment, aes(x = price_category, y = count, fill = description_sentiment)) +
  geom_col(position = "dodge") +
  labs(title = "Sentiment Analysis by Price Range", x = "Price Category", y = "Number of Reviews")


# Boxplot of Sentiment vs Points (Wine Rating)
ggplot(df, aes(x = title_sentiment, y = points, fill = title_sentiment)) +
  geom_boxplot() +
  labs(title = "Boxplot of Sentiment vs Wine Points", x = "Sentiment", y = "Wine Rating (Points)") +
  theme_minimal()






# Create a Document-Term Matrix (DTM) for the `description` column
dtm <- df %>%
  unnest_tokens(word, description) %>%
  anti_join(stop_words, by = "word") %>%
  count(id, word) %>%
  cast_dtm(document = id, term = word, value = n)


# Set the number of topics (choose based on trial or domain knowledge)
num_topics <- 5

# Fit the LDA model
lda_model <- LDA(dtm, k = num_topics, control = list(seed = 123))


# Extract topics
lda_topics <- tidy(lda_model, matrix = "beta")

# View top terms for each topic
top_terms <- lda_topics %>%
  group_by(topic) %>%
  slice_max(beta, n = 10) %>%
  ungroup() %>%
  arrange(topic, -beta)

print(top_terms)


# Plot top terms for each topic
ggplot(top_terms, aes(x = reorder_within(term, beta, topic), y = beta, fill = factor(topic))) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ topic, scales = "free_y") +
  coord_flip() +
  scale_x_reordered() +
  labs(title = "Top Terms in Each Topic",
       x = "Terms",
       y = "Beta (Importance)") +
  theme_minimal()

# Extract topic distribution for each document
doc_topics <- tidy(lda_model, matrix = "gamma")
doc_topics_sample <- doc_topics %>%
  sample_n(1000)  # Randomly sample 1000 documents

topic_summary <- doc_topics %>%
  group_by(topic) %>%
  summarise(mean_gamma = mean(gamma))

ggplot(topic_summary, aes(x = factor(topic), y = mean_gamma, fill = factor(topic))) +
  geom_col() +
  labs(title = "Average Topic Proportion",
       x = "Topic",
       y = "Average Proportion",
       fill = "Topic") +
  theme_minimal()


print(colnames(df))

# task 4
# Step 1: Normalize Numeric Variables
df_numeric <- df %>%
  select(points, price) %>%
  mutate(across(everything(), scale))  # Scale numeric variables

# Step 2: Compute WCSS for Elbow Method
set.seed(123)
wcss <- vector("numeric", length = 10)

for (k in 1:10) {
  kmeans_model <- kmeans(df_numeric, centers = k, nstart = 25)
  wcss[k] <- kmeans_model$tot.withinss
}

# Step 3: Plot Elbow Method
elbow_plot <- data.frame(k = 1:10, wcss = wcss)

ggplot(elbow_plot, aes(x = k, y = wcss)) +
  geom_line(color = "blue", size = 1) +
  geom_point(color = "red", size = 2) +
  labs(title = "Elbow Method for Optimal K",
       x = "Number of Clusters (K)",
       y = "WCSS (Within-Cluster Sum of Squares)") +
  theme_minimal()

# Step 4: Apply K-Means with Optimal K
optimal_k <- 4  # Choose optimal k based on the Elbow Method
set.seed(123)
kmeans_model <- kmeans(df_numeric, centers = optimal_k, nstart = 25)

# Add cluster labels to the dataset
df$cluster <- as.factor(kmeans_model$cluster)

# Step 5: Visualize Clusters
ggplot(df, aes(x = price, y = points, color = cluster)) +
  geom_point(alpha = 0.7) +
  labs(title = "K-Means Clustering: Price vs Points",
       x = "Price",
       y = "Points",
       color = "Cluster") +
  theme_minimal()



# Aggregate average price and points by country
heatmap_data <- df %>%
  group_by(country) %>%
  summarise(avg_price = mean(price, na.rm = TRUE),
            avg_points = mean(points, na.rm = TRUE)) %>%
  arrange(desc(avg_price))

# Plot heatmap
ggplot(heatmap_data, aes(x = avg_price, y = avg_points, label = country)) +
  geom_point(aes(color = avg_points, size = avg_price)) +
  geom_text(vjust = 1.5, hjust = 1, size = 3) +
  labs(title = "Price vs. Points by Country",
       x = "Average Price",
       y = "Average Points",
       color = "Avg Points",
       size = "Avg Price") +
  theme_minimal()



# Tokenize words and filter out stop words
word_pairs <- df %>%
  unnest_tokens(word, description) %>%
  filter(!word %in% stop_words$word) %>%
  pairwise_count(word, id, sort = TRUE)

# Convert to graph format
graph <- graph_from_data_frame(word_pairs[1:50, ])

# Plot word association graph
ggraph(graph, layout = "fr") +
  geom_edge_link(aes(edge_alpha = n), show.legend = FALSE) +
  geom_node_point(color = "lightblue", size = 5) +
  geom_node_text(aes(label = name), repel = TRUE) +
  theme_void() +
  labs(title = "Word Associations in Wine Descriptions")
