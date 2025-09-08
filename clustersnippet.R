library(ggplot2)
library(dplyr)
library(tidyr)
library(cluster)
library(fpc)

# Silhouette curve across k + per-k silhouette plots (k=2..4)
set.seed(1)
sil_df <- purrr::map_dfr(2:8, function(k){
  km  <- kmeans(pca_data, centers = k, nstart = 50, iter.max = 100)
  sil <- cluster::silhouette(km$cluster, dist(pca_data))
  tibble(k = k, mean_sil = mean(sil[, 3]))
})
p1 <- ggplot(sil_df, aes(k, mean_sil)) +
  geom_line() + geom_point() +
  scale_x_continuous(breaks = 2:8) +
  labs(title = "Average silhouette width by k", x = "k", y = "Mean silhouette")
ggsave("./figs/01_silhouette_curve.png", p1, width = 7, height = 4, dpi = 200)

plot_silhouette <- function(k){
  km  <- kmeans(pca_data, centers = k, nstart = 50, iter.max = 100)
  sil <- cluster::silhouette(km$cluster, dist(pca_data))
  plot(sil, border = NA, main = paste0("Silhouette plot (k=", k, ")"))
}
png("./figs/01b_silhouette_k2.png", 1200, 800); plot_silhouette(2); dev.off()
png("./figs/01c_silhouette_k3.png", 1200, 800); plot_silhouette(3); dev.off()
png("./figs/01d_silhouette_k4.png", 1200, 800); plot_silhouette(4); dev.off()

# PCA map (PC1 vs PC2) colored by clusters, faceted for k=2/3/4
df_pca <- data.frame(
  PC1 = res_pca$x[,1],
  PC2 = res_pca$x[,2],
  cluster_2 = data$cluster_2,
  cluster_3 = data$cluster_3,
  cluster_4 = data$cluster_4
)

pca_long <- df_pca %>%
  pivot_longer(starts_with("cluster_"),
               names_to = "k", values_to = "cluster") %>%
  mutate(k = case_when(
    k == "cluster_2" ~ "k = 2",
    k == "cluster_3" ~ "k = 3",
    k == "cluster_4" ~ "k = 4",
    TRUE ~ k
  ))

p2 <- ggplot(pca_long, aes(PC1, PC2, color = cluster)) +
  geom_point(alpha = 0.65, size = 1.7) +
  stat_ellipse(aes(group = cluster), linetype = 2, linewidth = 0.4) +
  facet_wrap(~ k, ncol = 3) +
  labs(title = "PCA separation by k", x = "PC1", y = "PC2") +
  theme(legend.position = "bottom")
ggsave("./figs/03_pca_facets_k2_k3_k4.png", p2, width = 10, height = 4.5, dpi = 200)

# Stability (bootstrap Jaccard) bar plots via fpc::clusterboot for k=2/3/4
set.seed(123)
run_boot <- function(k){
  cb <- fpc::clusterboot(
    pca_data, B = 200,
    clustermethod = kmeansCBI, krange = k,
    seed = 123, count = FALSE, nstart = 50, iter.max = 100
  )
  tibble(k = k, cluster = seq_along(cb$bootmean), jaccard = cb$bootmean)
}
stab_df <- dplyr::bind_rows(run_boot(2), run_boot(3), run_boot(4))
p5 <- ggplot(stab_df, aes(factor(cluster), jaccard)) +
  geom_col() +
  facet_wrap(~ k, nrow = 1, labeller = label_both) +
  geom_hline(yintercept = 0.75, linetype = 2) +
  ylim(0, 1) +
  labs(title = "Cluster stability (bootstrap Jaccard)", x = "Cluster", y = "Jaccard")
ggsave("./figs/05_stability_jaccard.png", p5, width = 9.5, height = 3.8, dpi = 200)
