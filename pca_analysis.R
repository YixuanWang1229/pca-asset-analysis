# ==========================================
# PCA, MDS and Sammon Mapping Asset Analysis
# ==========================================

rm(list = ls())
cat("\014")

# Packages
library(tidyverse)
library(MASS)

# --------------------------
# 1. Load data
# --------------------------
market <- read.csv("Market.csv")
sampleb <- read.csv("SampleB.csv")

# --------------------------
# 2. Basic data checks
# --------------------------
anyNA(market)
anyNA(sampleb)

# Keep numeric columns only if needed
market_num  <- market %>% select(where(is.numeric))
sampleb_num <- sampleb %>% select(where(is.numeric))

# Sample sizes
dim(market_num)
dim(sampleb_num)

# --------------------------
# 3. Basic summary statistics
# --------------------------
market_stats <- data.frame(
  variable = names(market_num),
  mean = sapply(market_num, mean, na.rm = TRUE),
  sd   = sapply(market_num, sd, na.rm = TRUE),
  max  = sapply(market_num, max, na.rm = TRUE)
)
print(market_stats)

sampleb_stats <- data.frame(
  variable = names(sampleb_num),
  mean = sapply(sampleb_num, mean, na.rm = TRUE),
  sd   = sapply(sampleb_num, sd, na.rm = TRUE),
  max  = sapply(sampleb_num, max, na.rm = TRUE)
)
print(head(sampleb_stats, 20))

# --------------------------
# 4. Histograms
# --------------------------
hist(unlist(sampleb_num),
     breaks = 50,
     main = "Histogram: All Stocks Monthly Returns",
     xlab = "Monthly Return")

hist(market_num[[1]],
     breaks = 30,
     main = "Histogram: Market Monthly Returns",
     xlab = "Monthly Return")

# Optional: one stock with visible outliers
if ("E23579" %in% names(sampleb_num)) {
  hist(sampleb_num$E23579,
       breaks = 30,
       main = "Histogram of E23579 (with outliers)",
       xlab = "Monthly Return")
}

# --------------------------
# 5. Standardize and transpose
#    rows = stocks, cols = time
# --------------------------
sampleb_t <- t(sampleb_num)
sampleb_scaled <- scale(sampleb_t)

# --------------------------
# 6. Correlation-based distance
# --------------------------
cor_mat <- cor(t(sampleb_scaled), use = "pairwise.complete.obs")
dist_mat <- as.dist(1 - cor_mat)

# --------------------------
# 7. Classical MDS
# --------------------------
mds_fit <- cmdscale(dist_mat, eig = TRUE, k = 2)

mds_points <- as.data.frame(mds_fit$points)
colnames(mds_points) <- c("Dim1", "Dim2")
mds_points$ticker <- rownames(mds_points)

# Goodness of fit
mds_gof <- mds_fit$GOF
print(mds_gof)

# Eigenvalues
print(head(mds_fit$eig, 10))
print(tail(mds_fit$eig, 10))

# MDS plot
ggplot(mds_points, aes(x = Dim1, y = Dim2, label = ticker)) +
  geom_text(size = 3) +
  labs(title = "2-dimensional Classical MDS of Stocks",
       x = "Dimension 1", y = "Dimension 2") +
  theme_minimal()

# --------------------------
# 8. Sammon mapping
# --------------------------
sammon_fit <- sammon(dist_mat)

sammon_points <- as.data.frame(sammon_fit$points)
colnames(sammon_points) <- c("Sammon1", "Sammon2")
sammon_points$ticker <- rownames(sammon_points)

ggplot(sammon_points, aes(x = Sammon1, y = Sammon2, label = ticker)) +
  geom_text(size = 3) +
  labs(title = "Sammon Mapping of Stocks",
       x = "Sammon 1", y = "Sammon 2") +
  theme_minimal()

# --------------------------
# 9. PCA
# --------------------------
pca_fit <- prcomp(t(sampleb_num), scale. = TRUE)

# Variance explained
pca_var <- pca_fit$sdev^2
pve <- pca_var / sum(pca_var)
cum_pve <- cumsum(pve)

pca_summary <- data.frame(
  PC = paste0("PC", seq_along(pve)),
  Variance_Explained = pve,
  Cumulative = cum_pve
)
print(head(pca_summary, 10))

# Scree plot
plot(pve, type = "b",
     main = "Scree Plot",
     xlab = "Principal Component",
     ylab = "Proportion of Variance Explained")

# --------------------------
# 10. PC1 vs market return
# --------------------------
pc_scores <- as.data.frame(pca_fit$x)
market_ret <- market_num[[1]]

# Align lengths if needed
n <- min(length(pc_scores$PC1), length(market_ret))
pc1 <- pc_scores$PC1[1:n]
mkt <- market_ret[1:n]

# Correlation
cor_pc1_market <- cor(pc1, mkt)
print(cor_pc1_market)

# Line comparison
plot(pc1, type = "l", lwd = 2,
     main = "PC1 vs Market Return",
     ylab = "Value", xlab = "Time")
lines(scale(mkt), lwd = 2, lty = 2)
legend("topright",
       legend = c("PC1", "Scaled Market Return"),
       lty = c(1, 2), bty = "n")

# Scatter plot
plot(mkt, pc1,
     main = "PC1 vs Market Return",
     xlab = "Market Return",
     ylab = "PC1 Score")
abline(lm(pc1 ~ mkt), lty = 2)

# --------------------------
# 11. Biplots
# --------------------------
biplot(pca_fit, scale = 0, main = "Correlation Biplot")
biplot(pca_fit, scale = 1, main = "Distance Biplot")

# --------------------------
# 12. Score matrix (PC1, PC2)
# --------------------------
score_matrix <- data.frame(
  ticker = rownames(pc_scores),
  PC1 = pc_scores$PC1,
  PC2 = pc_scores$PC2
)
print(head(score_matrix, 20))