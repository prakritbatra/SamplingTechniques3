# Load libraries
library(ggplot2)

# Parameters
target_error <- 2      # Margin of error
pop_sd <- 15           # Population standard deviation
conf_level <- 1.96     # 95% Confidence
k <- 20                # Elements per cluster
icc <- 0.05            # Intraclass Correlation Coefficient (rho)

# 1. Calculate Required Clusters
m_srs <- (conf_level^2 * pop_sd^2) / target_error^2
deff <- 1 + (k - 1) * icc
total_n_elements <- m_srs * deff
n_clusters <- ceiling(total_n_elements / k)

cat("Required Number of Clusters:", n_clusters, "\n")

# 2. Plotting the Design
set.seed(123)
df <- data.frame(
  Cluster = factor(rep(1:n_clusters, each = k)),
  ID = 1:(n_clusters * k),
  Value = rnorm(n_clusters * k, mean = 50, sd = 10)
)

ggplot(df, aes(x = Cluster, y = Value, color = Cluster)) +
  geom_jitter(width = 0.2, alpha = 0.6) +
  theme_minimal() +
  labs(title = "Cluster Sampling Design Visualization",
       subtitle = paste("Total Clusters:", n_clusters, "| Elements per Cluster:", k),
       x = "Cluster ID", y = "Measured Value") +
  theme(legend.position = "none")