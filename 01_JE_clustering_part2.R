
top_30_pareto <- head(pareto_df, 30)
top_30_pareto$index <- 1:nrow(top_30_pareto)


top_30_pareto <- merge(top_30_pareto, char_summary[, c("character", "Pareto")], by = "character")
top_30_pareto <- top_30_pareto[order(-top_30_pareto$TOTAL_SCORES), ]


p1 <- ggplot(top_30_pareto, aes(x = factor(character, levels = character), y = TOTAL_SCORES)) +
  geom_bar(aes(fill = Pareto), stat = "identity", alpha = 0.8) +
  geom_text(aes(label = paste0(round(Percentage), "%")), vjust = -0.5, size = 2.5, fontface = "bold", color = "darkred") +
  scale_fill_manual(name = "Pareto Class", values = c("P1" = "steelblue", "P2" = "gray60")) +
  theme_minimal() + 
  theme(
    axis.text.x = element_text(angle = 60, hjust = 1, face = "bold"),
    plot.title = element_text(hjust = 0.5, face = "bold", size = 13)
  ) +
  labs(
    title = "Narrative Architecture Footprint: Pareto Power Law Distribution (Jane Eyre)", 
    x = "Character Node", 
    y = "Total Narrative Volume Score\n(Cumulative Percentage labeled above bars)"
  )

ggsave(filename = file.path(desktop_dir, "figure1_pareto_chart.png"), plot = p1, width = 12, height = 6.5)


cluster_palette <- c("K1" = "#D95F02", "K2" = "#7570B3", "K3" = "#1B9E77", "K4" = "#E7298A")
p2 <- ggplot(final_analysis, aes(x = Components_Checked, y = TOTAL_SCORES, color = KMeans_Cluster)) +
  geom_jitter(size = 4, width = 0.15, alpha = 0.85) +
  scale_y_log10(labels = trans_format("log10", math_format(10^.x))) +
  scale_color_manual(values = cluster_palette) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 13),
    legend.position = "right"
  ) +
  labs(title = "Number of Components Checked vs Total Score", x = "Components Checked (C1 down to C6 spectrum)", y = "Total Score (Log Layout)", color = "K-Means Cluster") +
  geom_text(aes(label = as.character(character)), hjust = -0.15, vjust = 0.5, size = 2.8, check_overlap = TRUE, color = "black")

ggsave(filename = file.path(desktop_dir, "figure2_character_landscape.png"), plot = p2, width = 12, height = 7)

cat("\nExecution complete! Both charts have compiled successfully and are saved to your Desktop.\n")
