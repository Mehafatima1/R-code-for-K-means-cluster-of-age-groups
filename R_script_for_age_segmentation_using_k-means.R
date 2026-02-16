# ==============================================
# STEP 0: Load data
# ==============================================
# Assuming 'data.csv' has columns: age, HRV, BP, HeartRate, OtherPhysio1, ...
data <- read.csv("data.csv")

# Separate physiological variables (exclude age)
physio_vars <- data[, setdiff(names(data), "age")]

# Standardize variables
physio_scaled <- scale(physio_vars)

# ==============================================
# STEP 1: Run PCA
# ==============================================
pca_result <- prcomp(physio_scaled, center = TRUE, scale. = TRUE)
summary(pca_result)  # variance explained by each PC

# Extract top PCs (say 3)
pc_scores <- as.data.frame(pca_result$x[, 1:3])
colnames(pc_scores) <- c("PC1", "PC2", "PC3")

# Add PCs to original data
data <- cbind(data, pc_scores)

# Optional: visualize PC1 vs PC2
plot(data$PC1, data$PC2, col="blue", pch=19, xlab="PC1", ylab="PC2")

# ==============================================
# STEP 2: Clustering on PCs
# ==============================================
set.seed(123)  # reproducibility

# Try 2 clusters (adjust if needed)
kmeans_result <- kmeans(pc_scores, centers=2, nstart=25)
data$cluster <- kmeans_result$cluster

# Check cluster sizes
table(data$cluster)

# ==============================================
# STEP 3: Examine age distribution per cluster
# ==============================================
# Mean age per cluster
aggregate(age ~ cluster, data=data, FUN=mean)

# Boxplot
boxplot(age ~ cluster, data=data, main="Age distribution by physiological cluster")

# Optional: check PC patterns per cluster
boxplot(PC1 ~ cluster, data=data, main="PC1 by cluster")
boxplot(PC2 ~ cluster, data=data, main="PC2 by cluster")
boxplot(PC3 ~ cluster, data=data, main="PC3 by cluster")

# ==============================================
# STEP 4: Optional - regression / segmented analysis
# ==============================================
# Linear regression: PC3 ~ age
lm_pc3 <- lm(PC3 ~ age, data=data)
summary(lm_pc3)

# Segmented regression (if needed)
# install.packages("segmented")
library(segmented)
seg_pc3 <- segmented(lm_pc3, seg.Z = ~age)
summary(seg_pc3)
plot(seg_pc3, add=TRUE, col='red')

# ==============================================
# STEP 5: Define age cutoff from clusters
# ==============================================
# If cluster 1 is younger on average and cluster 2 older:
young_cluster <- which.min(aggregate(age ~ cluster, data=data, FUN=mean)$age)
old_cluster <- which.max(aggregate(age ~ cluster, data=data, FUN=mean)$age)

age_cutoff <- median(data$age[data$cluster == old_cluster])
cat("Suggested age cutoff based on clusters:", age_cutoff, "\n")

# split data
data$age_group <- ifelse(data$age <= age_cutoff, "young", "old")
table(data$age_group)
