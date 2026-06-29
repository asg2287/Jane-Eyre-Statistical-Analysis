
library(tidyverse)
library(ggplot2)


metrics <- c("N", "DC", "C", "I", "DN", "A")
spearman_matrix <- cor(as.matrix(master_full_data[, metrics]), method = "spearman")
spearman_melted <- as.data.frame(spearman_matrix) %>%
  mutate(Var1 = rownames(.)) %>%
  pivot_longer(-Var1, names_to = "Var2", values_to = "Correlation")

p1 <- ggplot(spearman_melted, aes(x = Var1, y = Var2, fill = Correlation)) +
  geom_tile(color = "white", lwd = 0.5) +
  geom_text(aes(label = sprintf("%.3f", Correlation)), color = "white", size = 3) +
  scale_fill_viridis_c(option = "mako", direction = -1, end = 0.9) +
  theme_minimal() +
  labs(title = "Jane Eyre Joint Distribution", subtitle = "Spearman Rank Coupling")


labeled_nodes <- master_full_data %>% 
  filter(CHARACTER %in% c("Jane", "Mr. Rochester", "St. John Rivers", "Mrs. Reed"))

p2 <- ggplot(master_full_data, aes(x = DC, y = I)) +
  geom_point(color = "#313695", size = 3, alpha = 0.6) +
  geom_text(data = labeled_nodes, aes(label = CHARACTER), 
            vjust = -1.2, fontface = "bold", size = 3) +
  theme_minimal() +
  labs(title = "Joint Scatter Space: DC vs. I", x = "Discussion of Character", y = "Interiority")


jp_data <- data.frame(
  Pair = c("Jane vs Mr. Rochester", "Jane vs St. John Rivers", "Jane vs Mrs. Reed"),
  P11 = c(0.526, 0.158, 0.342),
  Diagnostic = c(0.769, 0.545, 0.866)
)


ggsave("/Users/ale/Desktop/jane_eyre_correlation.png", plot = p1, width = 6, height = 5, dpi = 300)
ggsave("/Users/ale/Desktop/jane_eyre_scatterspace.png", plot = p2, width = 6, height = 5, dpi = 300)

cat("--- SUCCESS: Jane Eyre visualizations exported to Desktop! ---\n")
