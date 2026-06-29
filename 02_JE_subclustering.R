library(tidyverse)
library(cluster)

user_home <- Sys.getenv("HOME")
data_path <- file.path(user_home, "Downloads", "JaneEyreTagging_January11.csv")

if (!file.exists(data_path)) {
  stop(paste("File path structural error:", data_path))
}

raw_data <- read_csv(data_path, show_col_types = FALSE)
cleaned_data <- raw_data %>% rename_all(tolower)

n_col  <- "n"
c_col  <- "c"
i_col  <- "i"
a_col  <- "a"
dc_col <- "dc"
dn_col <- "dn"
char_col <- "character"

col_names <- colnames(cleaned_data)
if (!(n_col %in% col_names)) n_col <- col_names[str_detect(col_names, "^n$|mention")][1]
if (!(c_col %in% col_names)) c_col <- col_names[str_detect(col_names, "^c$|comm")][1]
if (!(i_col %in% col_names)) i_col <- col_names[str_detect(col_names, "^i$|inter")][1]
if (!(a_col %in% col_names)) a_col <- col_names[str_detect(col_names, "^a$|act")][1]
if (!(dc_col %in% col_names)) dc_col <- col_names[str_detect(col_names, "^dc$|disc")][1]
if (!(dn_col %in% col_names)) dn_col <- col_names[str_detect(col_names, "^dn$|desc")][1]
if (!(char_col %in% col_names)) char_col <- col_names[str_detect(col_names, "char")][1]

processed_data <- cleaned_data %>%
  mutate(
    across(c(!!sym(n_col), !!sym(c_col), !!sym(i_col), !!sym(a_col), !!sym(dc_col), !!sym(dn_col)),
           ~ ifelse(is.na(as.numeric(.)), 0, as.numeric(.)))
  )

char_data <- processed_data %>%
  group_by(Character = !!sym(char_col)) %>%
  summarize(
    N  = sum(get(n_col)),
    C  = sum(get(c_col)),
    I  = sum(get(i_col)),
    A  = sum(get(a_col)),
    DC = sum(get(dc_col)),
    DN = sum(get(dn_col)),
    .groups = "drop"
  ) %>%
  filter(!is.na(Character)) %>%
  mutate(Total_Score = N + C + I + A + DC + DN) %>%
  filter(Total_Score > 0) %>%
  select(-Total_Score)

matrix_data <- char_data %>%
  remove_rownames() %>%
  column_to_rownames(var = "Character")


cat("\n[PROCESSING] Matrix Split 1 (Jane Omitted)...\n")

global_sub_raw <- matrix_data[rownames(matrix_data) != "Jane", ]
global_sub_scaled <- scale(global_sub_raw)

distinct_points <- nrow(unique(global_sub_scaled))
centers_split1 <- min(4, distinct_points)

set.seed(42)
kmeans_global <- kmeans(global_sub_scaled, centers = centers_split1, nstart = 25)

global_rankings <- tibble(
  Raw_Cluster = kmeans_global$cluster,
  Total_Volume = rowSums(global_sub_raw)
) %>%
  group_by(Raw_Cluster) %>%
  summarize(Mean_Volume = mean(Total_Volume), .groups = "drop") %>%
  arrange(desc(Mean_Volume)) %>%
  mutate(Objective_Cluster = paste0("KK", row_number()))

global_map <- deframe(dplyr::select(global_rankings, Raw_Cluster, Objective_Cluster))

global_results <- data.frame(global_sub_raw) %>%
  mutate(
    Character = rownames(global_sub_raw),
    Lifetime_Score = rowSums(global_sub_raw),
    Subcluster = global_map[as.character(kmeans_global$cluster)]
  ) %>%
  dplyr::select(Character, Subcluster, Lifetime_Score, N, DC, C, I, DN, A) %>%
  arrange(Subcluster, desc(Lifetime_Score))

write_csv(global_results, "/Users/ale/JANE_EYRE_GLOBAL_SUBCLUSTERS.csv")

png("/Users/ale/JANE_EYRE_GLOBAL_CLUSTERS_4D.png", width = 2400, height = 1600, res = 300)
clusplot(global_sub_scaled, kmeans_global$cluster, color = TRUE, shade = TRUE,
         labels = 2, lines = 0, main = "Data Matrix Space Split 1",
         sub = "Identifier Node Omitted", family = "serif", font.main = 2)
dev.off()


cat("[PROCESSING] Matrix Split 2 (Core Matrix Block Omitted)...\n")

omit_core <- c("Jane", "Mr. Rochester", "St. John Rivers", "Adele", "Mrs. Fairfax", "Mrs. Reed", "Helen Burns", "Blanche Ingram", "Bessie", "Diana Rivers")
lower_tiers_raw <- matrix_data[!rownames(matrix_data) %in% omit_core, ]
lower_tiers_scaled <- scale(lower_tiers_raw)

distinct_points_lower <- nrow(unique(lower_tiers_scaled))
centers_split2 <- min(2, distinct_points_lower)

set.seed(42)
kmeans_lower <- kmeans(lower_tiers_scaled, centers = centers_split2, nstart = 25)

lower_rankings <- tibble(
  Raw_Cluster = kmeans_lower$cluster,
  Total_Volume = rowSums(lower_tiers_raw)
) %>%
  group_by(Raw_Cluster) %>%
  summarize(Mean_Volume = mean(Total_Volume), .groups = "drop") %>%
  arrange(desc(Mean_Volume)) %>%
  mutate(Objective_Cluster = paste0("PP", row_number())) # Edited KK5/KK6 matrix conversion step to PP1/PP2

lower_map <- deframe(dplyr::select(lower_rankings, Raw_Cluster, Objective_Cluster))

lower_results <- data.frame(lower_tiers_raw) %>%
  mutate(
    Character = rownames(lower_tiers_raw),
    Lifetime_Score = rowSums(lower_tiers_raw),
    Subcluster = lower_map[as.character(kmeans_lower$cluster)]
  ) %>%
  dplyr::select(Character, Subcluster, Lifetime_Score, N, DC, C, I, DN, A) %>%
  arrange(Subcluster, desc(Lifetime_Score))

write_csv(lower_results, "/Users/ale/JANE_EYRE_ISOLATED_PERIPHERALS.csv")

plot_subset <- lower_results %>% head(50)

peripheral_plot <- ggplot(plot_subset, aes(x = reorder(Character, Lifetime_Score), y = Lifetime_Score, fill = Subcluster)) +
  geom_bar(stat = "identity", width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = c("PP1" = "#1E8449", "PP2" = "#7FB3D5")) + # Re-targeted colors for modified string labels
  labs(
    title = "Isolated P2 Subclustering", # Assigned requested title string
    subtitle = NULL,                      # Removed subtitle assignment entirely
    x = "",
    y = "Aggregate Metric Weight Vector"
  ) +
  theme_minimal(base_family = "serif") +
  theme(
    plot.title = element_text(face = "bold", size = 11),
    axis.text.y = element_text(size = 6.5, face = "bold"),
    legend.position = "bottom"
  )

ggsave("/Users/ale/JANE_EYRE_PERIPHERAL_BARS.png", plot = peripheral_plot, width = 9, height = 8, dpi = 300)


cat("\n==================================================================\n")
cat("SUCCESS: Pipeline execution complete.\n")
cat("Target Output Verification:\n")
cat(" -> /Users/ale/JANE_EYRE_GLOBAL_SUBCLUSTERS.csv\n")
cat(" -> /Users/ale/JANE_EYRE_ISOLATED_PERIPHERALS.csv\n")
cat(" -> /Users/ale/JANE_EYRE_GLOBAL_CLUSTERS_4D.png\n")
cat(" -> /Users/ale/JANE_EYRE_PERIPHERAL_BARS.png\n")
cat("==================================================================\n")
