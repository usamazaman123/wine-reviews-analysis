# Wine Reviews Analysis

This project explores a dataset of wine reviews using text mining, sentiment analysis, topic modeling, and clustering. The goal is to extract meaningful insights from reviews and uncover patterns related to price, quality, and customer opinion.

## Overview

The dataset includes various features such as wine title, description, price, country, and points. Key tasks in this analysis include:
- Cleaning and preprocessing text data
- Sentiment analysis of titles and descriptions
- Topic modeling using Latent Dirichlet Allocation (LDA)
- Clustering using K-means on price and point data

## Libraries Used

- tidyverse
- tidytext
- topicmodels
- wordcloud
- ggplot2
- tm
- dplyr
- RColorBrewer
- textdata

---

## 1. Exploratory Data Analysis

### Price Distribution
The distribution of wine prices shows a right-skewed pattern, with most wines priced under $100.

![Price Histogram](output/Rplot01.png)

### Density of Prices
A smoother view using a density plot reveals the concentration of prices among more affordable wines.

![Price Density](output/Rplot13.png)

---

## 2. Sentiment Analysis

### Title Sentiment Distribution
Sentiment analysis on wine titles using the Bing lexicon. Positive sentiments were more common overall.

![Title Sentiment](output/Rplot05.png)

### Description Sentiment Distribution
Reviews tend to carry more neutral or slightly positive tone in descriptions.

![Description Sentiment](output/Rplot08.png)

---

## 3. Topic Modeling

LDA topic modeling was applied to extract key topics from wine descriptions.

![Topic Terms](output/Rplot05.png)

Each topic is represented by its top 10 keywords, providing insight into common review themes such as taste, aroma, region, and aging.

---

## 4. Clustering

K-means clustering on scaled price and point data was used to segment wines into 4 groups.

![K-Means Clustering](output/Rplot12.png)

Clusters helped identify segments such as:
- High price, high rating wines
- Budget-friendly wines with decent scores

---

## Conclusion

This analysis demonstrates how natural language processing and machine learning can uncover patterns in unstructured wine review data. It combines text mining and clustering to support informed decisions for wine retailers, sommeliers, and enthusiasts.

---

## How to Reproduce

1. Clone the repository
2. Open `Wine_Review_Analysis.Rmd` in RStudio
3. Place the dataset `MS4S09_CW_Reviews.csv` in the working directory
4. Knit the RMarkdown to HTML or use the plots and insights for further ML pipelines

---

## Author

**Muhammad Usama Zaman**  
[GitHub](https://github.com/usamazaman123) • 
[Kaggle](https://www.kaggle.com/muhammadusamazaman)
