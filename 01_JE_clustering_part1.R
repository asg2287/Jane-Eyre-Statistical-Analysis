
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")
if (!requireNamespace("scales", quietly = TRUE)) install.packages("scales")
library(ggplot2)
library(scales)


downloads_dir <- "~/Downloads"
desktop_dir <- "~/Desktop"
file_path <- file.path(downloads_dir, "JaneEyreTagging_January11.csv")


raw_lines <- readLines(file_path, skipNul = TRUE, warn = FALSE)
raw_lines <- gsub("\0", "", raw_lines)
jane_data <- read.csv(text = raw_lines, stringsAsFactors = FALSE, header = TRUE)


names(jane_data) <- toupper(names(jane_data))


columns_to_remove <- c("B", "FID")
jane_data <- jane_data[, !(names(jane_data) %in% columns_to_remove), drop = FALSE]


jane_data <- jane_data[!grepl('^[“"”\']|[!,“»”«]|^\\s*$', jane_data$CHARACTER), ]


exclude_patterns <- "nature|heaven|god" 
jane_data <- jane_data[!grepl(exclude_patterns, jane_data$CHARACTER, ignore.case = TRUE), ]
jane_data <- jane_data[!(tolower(jane_data$CHARACTER) %in% tolower(c("Hem"))), ]


component_tags <- c("N", "C", "I", "A", "DC", "DN")


for (tag in component_tags) {
  jane_data[[tag]] <- as.numeric(jane_data[[tag]])
  jane_data[[tag]][is.na(jane_data[[tag]])] <- 0
}


char_summary <- aggregate(
  cbind(N, C, I, A, DC, DN) ~ CHARACTER, 
  data = jane_data, 
  FUN = sum, 
  na.rm = TRUE
)


names(char_summary)[names(char_summary) == "CHARACTER"] <- "character"


char_summary$TOTAL_SCORES <- rowSums(char_summary[, component_tags])
char_summary <- char_summary[char_summary$TOTAL_SCORES > 0, ]


pareto_df <- char_summary[order(-char_summary$TOTAL_SCORES), c("character", "TOTAL_SCORES")]
pareto_df$Cumulative_Score <- cumsum(pareto_df$TOTAL_SCORES)
total_footprint <- sum(pareto_df$TOTAL_SCORES)
pareto_df$Percentage <- if(total_footprint > 0) (pareto_df$Cumulative_Score / total_footprint) * 100 else 0


char_summary$Pareto <- ifelse(
  char_summary$character %in% head(pareto_df$character, sum(pareto_df$Percentage <= 80) + 1), 
  "P1", "P2"
)

write.csv(pareto_df, file = file.path(desktop_dir, "test1_pareto_analysis.csv"), row.names = FALSE)


set.seed(42)
scaled_matrix <- scale(char_summary[, component_tags])
scaled_matrix[is.na(scaled_matrix)] <- 0

num_centers <- min(3, nrow(unique(scaled_matrix)))
kmeans_fit <- kmeans(scaled_matrix, centers = num_centers, nstart = 25)

raw_clusters <- kmeans_fit$cluster
unique_raw_clusters <- unique(raw_clusters)
max_scores <- sapply(unique_raw_clusters, function(c_id) {
  max(char_summary$TOTAL_SCORES[raw_clusters == c_id])
})

ordered_raw_clusters <- unique_raw_clusters[order(-max_scores)]
cluster_labels <- character(length(raw_clusters))

for (idx in seq_along(ordered_raw_clusters)) {
  c_num <- ordered_raw_clusters[idx]
  cluster_labels[raw_clusters == c_num] <- paste0("K", idx)
}
char_summary$KMeans_Cluster <- cluster_labels

write.csv(char_summary[, c("character", component_tags, "TOTAL_SCORES", "KMeans_Cluster")], 
          file = file.path(desktop_dir, "test2_kmeans_clusters.csv"), row.names = FALSE)


char_summary$Components_Checked <- rowSums(char_summary[, component_tags] > 0)
char_summary$Functional_Tier <- paste0("C", char_summary$Components_Checked)
char_summary$Functional_Tier[char_summary$Components_Checked == 0] <- "C1"

final_analysis <- char_summary[order(-char_summary$TOTAL_SCORES), 
                               c("character", component_tags, "TOTAL_SCORES", "KMeans_Cluster", "Components_Checked", "Functional_Tier", "Pareto")]

write.csv(final_analysis, file = file.path(desktop_dir, "test3_functional_tiers.csv"), row.names = FALSE)


top_30_pareto <- head(pareto_df, 30)
top_30_pareto$index <- 1:nrow(top_30_pareto)


top_30_pareto <- merge(top_30_pareto, char_summary[, c("character", "Pareto")], by = "character")
top_30_pareto <- top_30_pareto[order(-top_30_pareto$TOTAL_SCORES), ]

max_raw_score <- max(top_30_pareto$TOTAL_SCORES)
scale_factor <- max_raw_score / 100


p1 <- ggplot(top_30_pareto, aes(x = factor(character, levels = character))) +
  geom_bar(aes(y = TOTAL_SCORES, fill = Pareto), stat = "identity", alpha = 0.8) +
  geom_path(aes(y = Percentage * scale_factor, group = 1, color = "Cumulative %"), size = 1.2) +
  geom_point(aes(y = Percentage * scale_factor, color = "Cumulative %"), size = 2) +
  geom_hline(yintercept = 80 * scale_factor, linetype = "dotted", color = "darkred", size = 0.8) +
  scale_y_continuous(
    name = "Total Narrative Volume Score",
    sec_axis = sec_axis(~ . / scale_factor, name = "Cumulative Percentage (%)", labels = function(x) paste0(round(x), "%"))
  ) +
  scale_fill_manual(name = "Pareto Class", values = c("P1" = "steelblue", "P2" = "gray60")) +
  scale_color_manual(name = "Trend Metrics", values = c("Cumulative %" = "darkred")) +
  theme_minimal() + 
  theme(
    axis.text.x = element_text(angle = 60, hjust = 1, face = "bold"),
    axis.title.y.right = element_text(color = "darkred", face = "bold"),
    plot.title = element_text(hjust = 0.5, face = "bold", size = 13)
  ) +
  labs(title = "Narrative Architecture Footprint: Pareto Power Law Distribution (Jane Eyre)", x = "Character Node")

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

cat("\nExecution complete! Charts and tables successfully saved directly to Desktop.\n")
