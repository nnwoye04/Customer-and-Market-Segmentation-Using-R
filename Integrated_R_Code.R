# GROUP 3 - CUSTOMER AND MARKET SEGMENTATION USING R
# Run the sections sequentially in a fresh RStudio session.
# The Excel (.xlsx) dataset should be selected when prompted in Step 2.

# STEP 1: INSTALL PACKAGES (only needed once), THEN LOAD THEM
packages <- c('readxl', 'cluster', 'mclust', 'dplyr', 'tidyr', 'ggplot2', 'corrplot', 'factoextra', 'knitr', 'scales')
missing_packages <- setdiff(packages, rownames(installed.packages()))
if (length(missing_packages) > 0) install.packages(missing_packages)
invisible(lapply(packages, library, character.only = TRUE))


# STEP 2: IMPORT DATA


library(readxl)

# Select the existing Excel dataset
file_path <- file.choose()

# Import the dataset
online_shoppers_intention <- read_excel(file_path)

# Confirm successful import
print(dim(online_shoppers_intention))
head(online_shoppers_intention)

# Create output folder
output_dir <- file.path(
  dirname(normalizePath(file_path)),
  "Group3_Results"
)

dir.create(
  output_dir,
  showWarnings = FALSE,
  recursive = TRUE
)

# STEP 3: INSPECT DATA
dim(online_shoppers_intention)
head(online_shoppers_intention)
str(online_shoppers_intention)
names(online_shoppers_intention)
summary(online_shoppers_intention)
sapply(online_shoppers_intention, class)
colSums(is.na(online_shoppers_intention))
sum(duplicated(online_shoppers_intention))
table(online_shoppers_intention$VisitorType)
table(online_shoppers_intention$Weekend)
table(online_shoppers_intention$Revenue)
table(online_shoppers_intention$Month)

# STEP 4: CLEAN AND SELECT EIGHT CLUSTERING VARIABLES
# Convert explicitly; your Excel dataset may already have this as numeric.
online_shoppers_intention$BounceRates <- as.numeric(online_shoppers_intention$BounceRates)
online_shoppers_intention$ExitRates <- as.numeric(online_shoppers_intention$ExitRates)
online_shoppers_intention$PageValues <- as.numeric(online_shoppers_intention$PageValues)
cluster_vars <- c('Administrative', 'Administrative_Duration',
                  'Informational', 'Informational_Duration',
                  'ProductRelated', 'ProductRelated_Duration',
                  'BounceRates', 'ExitRates')
cluster_data <- online_shoppers_intention[, cluster_vars]
str(cluster_data)
colSums(is.na(cluster_data))
stopifnot(nrow(cluster_data) == 12330L, !anyNA(cluster_data))
# Keep the 125 duplicates for comparability with the group report.

# STEP 5: DESCRIPTIVE STATISTICS - TABLE 3.1
summary_table <- data.frame(
  Variable = names(cluster_data),
  Mean = sapply(cluster_data, mean),
  Median = sapply(cluster_data, median),
  SD = sapply(cluster_data, sd),
  Minimum = sapply(cluster_data, min),
  Maximum = sapply(cluster_data, max),
  row.names = NULL
)
summary_display <- summary_table
summary_display[, 2:6] <- round(summary_display[, 2:6], 2)
rate_rows <- summary_display$Variable %in% c('BounceRates', 'ExitRates')
summary_display[rate_rows, 2:6] <- round(summary_table[rate_rows, 2:6], 4)
# Format each row to preserve trailing zeros in the report table.
for (j in 2:6) {
  summary_display[[j]] <- ifelse(rate_rows,
    sprintf("%.4f", summary_table[[j]]),
    sprintf("%.2f", summary_table[[j]]))
}
print(summary_display, row.names = FALSE)
# Four-decimal values for the two rate variables:
print(round(summary_table[rate_rows, 2:6], 4))
knitr::kable(summary_display, caption = 'Table 3.1: Descriptive Statistics')


# STEP 6: HISTOGRAMS OF EIGHT BEHAVIOURAL VARIABLES


library(ggplot2)
library(tidyr)
library(dplyr)
library(scales)

histogram_data <- cluster_data %>%
  pivot_longer(
    cols = everything(),
    names_to = "Variable",
    values_to = "Value"
  )

# Maintain the original variable order
histogram_data$Variable <- factor(
  histogram_data$Variable,
  levels = names(cluster_data)
)

histogram_plot <- ggplot(
  histogram_data,
  aes(x = Value)
) +
  geom_histogram(
    bins = 30,
    fill = "steelblue",
    color = "white"
  ) +
  facet_wrap(
    ~ Variable,
    scales = "free",
    ncol = 2
  ) +
  scale_y_continuous(
    breaks = scales::breaks_pretty(n = 3),
    labels = scales::label_comma()
  ) +
  scale_x_continuous(
    breaks = scales::breaks_pretty(n = 4)
  ) +
  labs(
    title = "Distribution of Behavioural Variables",
    x = "Value",
    y = "Frequency"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text = element_text(
      face = "bold",
      size = 11
    ),
    axis.text = element_text(size = 10),
    panel.spacing = grid::unit(1.5, "lines"),
    plot.title = element_text(
      face = "bold",
      hjust = 0.5,
      size = 16
    ),
    panel.grid.minor = element_blank()
  )

print(histogram_plot)

# Save high-resolution figure
ggsave(
  filename = file.path(
    output_dir,
    "Behavioural_Histograms.png"
  ),
  plot = histogram_plot,
  width = 12,
  height = 14,
  dpi = 300,
  bg = "white"
)


# STEP 7: PEARSON CORRELATIONS AND HEATMAP
cor_matrix <- cor(cluster_data, method = 'pearson')
print(round(cor_matrix, 2))
corrplot::corrplot(cor_matrix, method = 'color', type = 'upper',
                   addCoef.col = 'black', tl.col = 'black', tl.srt = 45,
                   number.cex = 0.7)

# STEP 8: OPTIONAL BIVARIATE GRAPH
print(ggplot2::ggplot(online_shoppers_intention,
                      ggplot2::aes(x = BounceRates, y = PageValues,
                                   color = factor(Revenue))) +
  ggplot2::geom_point(alpha = 0.35, size = 1) +
  ggplot2::scale_color_manual(values = c('FALSE' = 'red', 'TRUE' = 'blue'),
                              labels = c('No Purchase', 'Purchase'),
                              name = 'Revenue') +
  ggplot2::labs(title = 'Page Values vs Bounce Rates by Revenue',
                x = 'Bounce Rate', y = 'Page Value') +
  ggplot2::theme_minimal())

# STEP 9: LOG-TRANSFORM FIRST SIX VARIABLES, THEN Z-SCORE ALL EIGHT
cluster_transformed <- cluster_data
cluster_transformed[, 1:6] <- log1p(as.matrix(cluster_data[, 1:6]))
cluster_scaled <- scale(cluster_transformed)
dim(cluster_scaled)
head(cluster_scaled)

# STEP 10: Determine the Optimal Number of Clusters
# Using the Elbow Method

library(factoextra)

# Set seed for reproducibility
set.seed(123)

# Generate the elbow plot
elbow_plot <- fviz_nbclust(
  cluster_scaled,
  FUNcluster = kmeans,
  method = "wss",
  k.max = 10,
  nstart = 25
) +
  ggplot2::labs(
    title = "Elbow Method for Optimal Number of Clusters",
    x = "Number of Clusters (K)",
    y = "Total Within-Cluster Sum of Squares (WSS)"
  )




print(elbow_plot)
ggsave(file.path(output_dir, "Elbow.png"), elbow_plot, width=8, height=5, dpi=300)

# STEP 10B: SILHOUETTE VALIDATION
# Fit each candidate on the full dataset; evaluate a fixed sample of 3000.
# This avoids constructing a full 12330 x 12330 distance matrix.
set.seed(123)
sample_index <- sample(seq_len(nrow(cluster_scaled)), 3000)
sample_dist <- dist(cluster_scaled[sample_index, , drop=FALSE])
silhouette_results <- data.frame(K=2:10, Average_Silhouette=NA_real_)
for (i in seq_len(nrow(silhouette_results))) {
  set.seed(123)
  candidate <- kmeans(cluster_scaled, centers=silhouette_results$K[i],
                      nstart=25, iter.max=100)
  sw <- cluster::silhouette(candidate$cluster[sample_index], sample_dist)
  silhouette_results$Average_Silhouette[i] <- mean(sw[, "sil_width"])
}
print(silhouette_results)
print(silhouette_results[which.max(silhouette_results$Average_Silhouette), ])
silhouette_plot <- ggplot(silhouette_results, aes(K, Average_Silhouette)) +
  geom_line() + geom_point(size=3) + scale_x_continuous(breaks=2:10) +
  labs(title="Silhouette Analysis (3000 sampled sessions)",
       x="Number of clusters (K)", y="Average silhouette width") + theme_minimal(base_size=13)
print(silhouette_plot)
ggsave(file.path(output_dir, "Silhouette.png"), silhouette_plot, width=8, height=5, dpi=300)
# Compare with the elbow; do not assume K=4 maximizes silhouette width.

# STEP 11: FOUR-CLUSTER K-MEANS MODEL

# Set seed for reproducibility
set.seed(123)

# Perform K-means clustering
kmeans_result <- kmeans(
  cluster_scaled,
  centers = 4,
  nstart = 25,
  iter.max = 100
)

# Display number of sessions in each cluster
kmeans_result$size

# Display standardized cluster centres
round(kmeans_result$centers, 2)

# Display total within-cluster sum of squares
kmeans_result$tot.withinss



# STEP 11B: SENSITIVITY ANALYSIS

library(mclust)

# Examine correlations after transformation
print(round(cor(cluster_scaled), 3))

# TEST 1: Remove two highly correlated variables

reduced_vars <- setdiff(
  colnames(cluster_scaled),
  c("ExitRates", "ProductRelated_Duration")
)

reduced_data <- cluster_scaled[, reduced_vars, drop = FALSE]

set.seed(123)

reduced_model <- kmeans(
  reduced_data,
  centers = 4,
  nstart = 25,
  iter.max = 100
)

ari_correlated <- mclust::adjustedRandIndex(
  kmeans_result$cluster,
  reduced_model$cluster
)

# TEST 2: Remove exact duplicate records
unique_rows <- !duplicated(
  readxl::read_excel(file_path)
)

print(sum(!unique_rows))

unique_data <- scale(
  cluster_transformed[unique_rows, ]
)

set.seed(123)

unique_model <- kmeans(
  unique_data,
  centers = 4,
  nstart = 25,
  iter.max = 100
)

ari_duplicates <- mclust::adjustedRandIndex(
  kmeans_result$cluster[unique_rows],
  unique_model$cluster
)

# TEST 3: Retain one variable from each
# strongly correlated pair

four_vars <- c(
  "Administrative",
  "Informational",
  "ProductRelated",
  "BounceRates"
)

four_var_data <- cluster_scaled[, four_vars, drop = FALSE]

set.seed(123)

four_var_model <- kmeans(
  four_var_data,
  centers = 4,
  nstart = 25,
  iter.max = 100
)

ari_four_vars <- mclust::adjustedRandIndex(
  kmeans_result$cluster,
  four_var_model$cluster
)

# Summarize sensitivity results

sensitivity_results <- data.frame(
  Model = c(
    "Original Model",
    "Two Correlated Variables Removed",
    "Duplicates Removed",
    "Four Correlated Variables Removed"
  ),
  Variables = c(8, 6, 8, 4),
  Sessions = c(
    nrow(cluster_scaled),
    nrow(reduced_data),
    nrow(unique_data),
    nrow(four_var_data)
  ),
  ARI = round(
    c(
      1,
      ari_correlated,
      ari_duplicates,
      ari_four_vars
    ), 4
  )
)

print(sensitivity_results)

# Display alternative cluster sizes

print(reduced_model$size)
print(unique_model$size)
print(four_var_model$size)

# Save sensitivity results

write.csv(
  sensitivity_results,
  file.path(output_dir, "Sensitivity_Analysis.csv"),
  row.names = FALSE
)

# STEP 12: ATTACH CLUSTER AND SEGMENT NAMES

# Create a copy of the original dataset
segmented_data <- online_shoppers_intention

# Attach cluster numbers
segmented_data$Cluster <- factor(kmeans_result$cluster)

# Verify the original cluster numbering before applying report labels.
if (!identical(as.integer(kmeans_result$size), c(879L,2214L,4209L,5028L))) {
  stop("Cluster sizes differ from the report. Inspect centres and reconcile labels before continuing.")
}
# Attach segment names
segmented_data$Segment <- factor(
  segmented_data$Cluster,
  levels = c("1", "2", "3", "4"),
  labels = c(
    "Low-Engagement Visitors",
    "Highly Engaged Information Seekers",
    "Active Product Browsers",
    "Casual Browsers"
  )
)

# Display number of sessions in each segment
table(segmented_data$Segment)

# STEP 13: ORIGINAL-SCALE CLUSTER CENTRES AND PAGE VALUES
cluster_averages <- segmented_data %>%
  dplyr::group_by(Cluster) %>%
  dplyr::summarise(dplyr::across(dplyr::all_of(cluster_vars), mean), .groups = 'drop')
print(cluster_averages)
knitr::kable(cluster_averages, digits = 2,
             caption = 'Average Browsing Behaviour by Cluster')
page_values_by_segment <- segmented_data %>%
  dplyr::group_by(Segment) %>%
  dplyr::summarise(Mean_PageValues = mean(PageValues),
                   Median_PageValues = median(PageValues), .groups = 'drop')
print(page_values_by_segment)

# STEP 14: CONVERSION, VISITOR TYPE AND WEEKEND PROFILES
segment_profiles <- segmented_data %>%
  dplyr::group_by(Cluster, Segment) %>%
  dplyr::summarise(
    Sessions = dplyr::n(),
    Segment_Percentage = round(100 * dplyr::n() / nrow(segmented_data), 2),
    Purchases = sum(Revenue == TRUE),
    Conversion_Rate = round(100 * mean(Revenue == TRUE), 2),
    Returning_Visitors = round(100 * mean(VisitorType == 'Returning_Visitor'), 2),
    Weekend_Visits = round(100 * mean(Weekend == TRUE), 2),
    .groups = 'drop')
print(segment_profiles)
knitr::kable(segment_profiles,
             caption = 'Purchasing and Visitor Characteristics by Segment')


# STEP 15: Month Analysis by Customer Segment

library(dplyr)

# 1. Count shopping sessions by segment and month
month_profile <- segmented_data %>%
  group_by(Cluster, Segment, Month) %>%
  summarise(
    Sessions = n(),
    .groups = "drop"
  ) %>%
  group_by(Cluster, Segment) %>%
  mutate(
    Percentage = round(
      Sessions / sum(Sessions) * 100, 2
    )
  ) %>%
  ungroup()

# Display monthly distribution
print(month_profile, n = Inf)

# 2. Identify the most common month in each segment
top_months <- month_profile %>%
  group_by(Cluster, Segment) %>%
  slice_max(
    order_by = Sessions,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup()

print(top_months)

# 3. Examine May and November specifically
may_nov_profile <- month_profile %>%
  filter(Month %in% c("May", "Nov")) %>%
  arrange(Cluster, Month)

print(may_nov_profile)

# STEP 16: BOXPLOTS FOR BOUNCE RATES, PAGE VALUES, PRODUCT DURATION
boxplot_data <- segmented_data %>%
  dplyr::select(Cluster, BounceRates, PageValues, ProductRelated_Duration) %>%
  tidyr::pivot_longer(cols = -Cluster, names_to = 'Variable', values_to = 'Value')
boxplot_plot <- ggplot2::ggplot(boxplot_data,
                      ggplot2::aes(x = Cluster, y = Value, fill = Cluster)) +
  ggplot2::geom_boxplot(show.legend = FALSE, outlier.alpha = 0.2) +
  ggplot2::facet_wrap(~ Variable, scales = 'free_y') +
  ggplot2::scale_y_continuous(labels = scales::comma) +
  ggplot2::labs(title = 'Behavioural Differences by Segment',
                x = 'Customer Segment', y = 'Value') +
  ggplot2::theme_minimal() +
  ggplot2::theme(axis.text.x = ggplot2::element_text(size = 12))
print(boxplot_plot)
ggsave(file.path(output_dir, "Figure_6_1_Boxplots.png"), boxplot_plot, width=10, height=5, dpi=300)

# STEP 17: PCA SCATTER PLOT - ONE COPY ONLY
pca <- prcomp(cluster_scaled, center = FALSE, scale. = FALSE)
pca_variance <- 100 * pca$sdev^2 / sum(pca$sdev^2)
print(round(pca_variance[1:2], 2))
print(round(sum(pca_variance[1:2]), 2))
pca_plot <- factoextra::fviz_cluster(kmeans_result, data = cluster_scaled,
                               geom = 'point', ellipse.type = 'convex',
                               ggtheme = ggplot2::theme_minimal(),
                               main = 'K-means Clusters in PCA Space')
print(pca_plot)
ggsave(file.path(output_dir, 'Figure_6_2_PCA.png'), pca_plot, width=8, height=6, dpi=300)

# STEP 18: SEGMENT SIZE BAR CHART
segment_sizes <- segmented_data %>% dplyr::count(Cluster, name = 'Sessions')
size_plot <- ggplot2::ggplot(segment_sizes,
                      ggplot2::aes(x = Cluster, y = Sessions, fill = Cluster)) +
  ggplot2::geom_col(show.legend = FALSE) +
  ggplot2::geom_text(ggplot2::aes(label = Sessions), vjust = -0.3) +
  ggplot2::labs(title = 'Segment Sizes', x = 'Customer Segment',
                y = 'Number of Sessions') +
  ggplot2::theme_minimal() +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 25, hjust = 1)) +
  ggplot2::expand_limits(y = 5500)
print(size_plot)
ggsave(file.path(output_dir, "Figure_6_3_Segment_Sizes.png"), size_plot, width=8, height=5, dpi=300)


# STEP 19: EXPORT RESULTS AND RECORD REPRODUCIBILITY INFORMATION
results <- list(Descriptive_Statistics=summary_display,
  Silhouette_Scores=silhouette_results, Sensitivity_Analysis=sensitivity_results,
  Segment_Profiles=segment_profiles, Monthly_Profiles=month_profile,
  May_November=may_nov_profile, Cluster_Averages=cluster_averages,
  PageValues=page_values_by_segment)
for (nm in names(results)) {
  write.csv(results[[nm]], file.path(output_dir, paste0(nm, ".csv")), row.names=FALSE)
}
write.csv(kmeans_result$centers, file.path(output_dir, "Standardized_Centres.csv"))
writeLines(capture.output(sessionInfo()), file.path(output_dir, "Session_Info.txt"))
print(sessionInfo())
cat("Results saved to:", output_dir, "\n")
