library(tidyverse)
library(ggdendro)

as_tibble(penguins)
penguins_clean <- as_tibble(penguins) |> ...
penguins_small <- penguins_clean |>
  group_by(species) |>
  slice_head(n = 10) |>
  ungroup()
penguins_small

# scaling
hclust_df <- penguins_small[,3:6] |> ...

# compute the distance
hclust_dist <- hclust_df |> ...

# compute the hierarchical clustering
hclust_results1 <- ...
hclust_results1

# visualize the results
ggdendro:: ggdendrogram(hclust_results1)

# a more complicated way to visualize the results
hclust_data1 <- ggdendro::dendro_data(hclust_results1)
hclust_segments1 <- as_tibble(hclust_data1$segments)
hclust_labels1 <- as_tibble(hclust_data1$labels) |>
  mutate(species = penguins_small$species[as.integer(label)])

p1 <- ggplot() +
  geom_segment(data = hclust_segments1,
               aes(x = x, y = y, xend = xend, yend = yend)) +
  geom_text(data = hclust_labels1,
            aes(x = x, y = y - 0.02, label = label,
                color = species), vjust = 1, size = 3) +
  labs(title = "Single Linkage") +
  theme_minimal() +
  theme(axis.title = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        panel.grid = element_blank(),
        legend.position = "bottom") +
  ylim(-0.1, 2.5)
p1

######################################################################
######################################################################
# on the full penguins data
hclust_df <- penguins_clean[,3:6] |> scale()
# compute the distance
hclust_dist <- hclust_df |> dist()

# compute the hierarchical clustering
hclust_results <- hclust(hclust_dist, method = "average")
hclust_results

# cut the tree into two clusters
hclust_clusters <- ...

dt <- penguins_clean |>
  mutate(cluster = as.factor(hclust_clusters))

dt |> count(cluster, species)

# visualizse the clustering results
dt |>
  ggplot(aes(x = bill_dep, y = flipper_len,
             color = cluster)) +
  geom_point()
