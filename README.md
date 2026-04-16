# Country Development Indicators Clustering Analysis

```r id="h3k9s1"
# ----------------------------------
# Load required libraries
# ----------------------------------
library(ggplot2)
library(dplyr)
library(tidyr)
library(corrplot)
library(dendextend)

# ----------------------------------
# Load and prepare data
# ----------------------------------
set.seed(23023083)

data <- read.csv("Country-data.csv")

# Create personal sample
my_data <- data[sample(nrow(data), 120, replace = FALSE), ]

cat("Student ID: 23023083 | Sample:", nrow(my_data), "rows x", ncol(my_data), "columns\n")

# ----------------------------------
# Reshape data for visualization
# ----------------------------------
long_data <- my_data %>%
  select(child_mort, exports, health, imports, income, inflation,
         life_expec, total_fer, gdpp) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "value")

# ----------------------------------
# Faceted histograms
# ----------------------------------
ggplot(long_data, aes(x = value)) +
  geom_histogram(fill = "steelblue", color = "white", bins = 20) +
  facet_wrap(~ variable, scales = "free", ncol = 3) +
  theme_minimal() +
  labs(
    title = "Distribution of Development Indicators",
    subtitle = "Note varying scales across variables",
    x = "Value",
    y = "Frequency"
  )

# ----------------------------------
# Correlation analysis
# ----------------------------------
numeric_vars <- my_data[, c(
  "child_mort", "exports", "health", "imports",
  "income", "inflation", "life_expec", "total_fer", "gdpp"
)]

cor_matrix <- cor(numeric_vars, method = "pearson")

corrplot(
  cor_matrix,
  method = "color",
  type = "upper",
  order = "hclust",
  addCoef.col = "black",
  tl.col = "black",
  tl.srt = 45,
  number.cex = 0.7,
  col = colorRampPalette(c("steelblue", "white", "darkred"))(200)
)

# ----------------------------------
# Scatterplots
# ----------------------------------
# GDP vs Income
ggplot(my_data, aes(x = gdpp, y = income)) +
  geom_point(alpha = 0.6, color = "steelblue", size = 3) +
  geom_smooth(method = "lm", se = TRUE, color = "darkred") +
  theme_minimal() +
  labs(
    title = "GDP per Capita vs Income",
    x = "GDP per Capita",
    y = "Income"
  )

# GDP vs Child Mortality (log scale)
ggplot(my_data, aes(x = gdpp, y = child_mort)) +
  geom_point(alpha = 0.6, color = "steelblue", size = 3) +
  geom_smooth(method = "lm", se = TRUE, color = "darkred") +
  scale_x_log10(
    breaks = c(1000, 2000, 5000, 10000, 20000, 50000, 100000),
    labels = scales::comma
  ) +
  theme_minimal() +
  labs(
    title = "GDP vs Child Mortality (Log Scale)",
    x = "GDP per Capita (log)",
    y = "Child Mortality"
  )

# ----------------------------------
# Standardization
# ----------------------------------
scaled_data <- scale(numeric_vars)

# Check transformation
colMeans(scaled_data)
apply(scaled_data, 2, sd)

# ----------------------------------
# Principal Component Analysis (PCA)
# ----------------------------------
pca_result <- prcomp(scaled_data, center = FALSE, scale. = FALSE)

variance_explained <- summary(pca_result)$importance
print(variance_explained)

variance_df <- data.frame(
  PC = paste0("PC", 1:length(pca_result$sdev)),
  StdDev = pca_result$sdev,
  Variance = pca_result$sdev^2 / sum(pca_result$sdev^2),
  Cumulative = cumsum(pca_result$sdev^2 / sum(pca_result$sdev^2))
)

print(variance_df)

# Loadings
loadings <- pca_result$rotation
print(loadings[, 1:4])

# ----------------------------------
# Elbow method for K-means
# ----------------------------------
wcss <- vector()

for (k in 1:10) {
  kmeans_result <- kmeans(scaled_data, centers = k, nstart = 25)
  wcss[k] <- kmeans_result$tot.withinss
}

elbow_data <- data.frame(k = 1:10, wcss = wcss)

ggplot(elbow_data, aes(x = k, y = wcss)) +
  geom_line(color = "steelblue") +
  geom_point(color = "darkred") +
  theme_minimal() +
  labs(
    title = "Elbow Method for Optimal Clusters",
    x = "Number of Clusters",
    y = "Within-Cluster Sum of Squares"
  )

# ----------------------------------
# K-means clustering
# ----------------------------------
optimal_k <- 3

set.seed(23023083)
final_kmeans <- kmeans(scaled_data, centers = optimal_k, nstart = 25)

my_data$cluster <- as.factor(final_kmeans$cluster)

# Cluster means
cluster_means <- my_data %>%
  group_by(cluster) %>%
  summarise(across(
    c(child_mort, life_expec, total_fer, gdpp, income,
      health, exports, imports, inflation),
    mean
  ))

print(cluster_means)

# ----------------------------------
# Hierarchical clustering
# ----------------------------------
dist_matrix <- dist(scaled_data, method = "euclidean")
hc_result <- hclust(dist_matrix, method = "ward.D2")

dend <- as.dendrogram(hc_result)

dend_colored <- dend %>%
  set("branches_k_color", k = optimal_k,
      value = c("steelblue", "darkred", "forestgreen")) %>%
  set("labels_cex", 0.6) %>%
  set("branches_lwd", 1.5)

plot(
  dend_colored,
  main = paste0("Hierarchical Clustering (", optimal_k, " Clusters)"),
  xlab = "Countries",
  ylab = "Distance"
)
Conclusion
The clustering analysis identifies three development profiles, revealing that health spending alone does not determine outcomes — despite similar GDP health expenditure, low-development countries experience far worse mortality and life expectancy than middle-development ones, highlighting the importance of institutional capacity.
```
---
