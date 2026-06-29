library(tidyverse)
library(ggplot2)
library(ggrepel)

base_je_dir <- "/Users/ale/Desktop/Jane Eyre"
riemann_output_dir <- file.path(base_je_dir, "JE Riemann")
input_file <- file.path("/Users/ale/Desktop", "JaneEyreTagging_January11 (2).csv")

if (!file.exists(input_file)) {
  stop(sprintf("[CRITICAL ERROR] Target tagging file missing at: %s", input_file))
}

if (dir.exists(riemann_output_dir)) {
  cat("Purging old folder artifacts to ensure a completely clean run...\n")
  unlink(riemann_output_dir, recursive = TRUE, force = TRUE)
}
dir.create(riemann_output_dir, recursive = TRUE, showWarnings = FALSE)


raw_comp_data <- read_csv(input_file, show_col_types = FALSE) %>%
  rename(Character = CHARACTER, Chapter = CHAPTER)


plot_data <- raw_comp_data %>%
  filter(
    !str_detect(Character, "(?i)carriage"),
    nchar(Character) <= 40,
    Character != "" & !is.na(Character)
  )

component_cols <- c("N", "C", "I", "A", "DC", "DN")
plot_data <- plot_data %>%
  mutate(Total_Score = rowSums(across(all_of(component_cols)), na.rm = TRUE))

generate_all_figures <- function(component) {
  
  subfolder_path <- file.path(riemann_output_dir, component)
  dir.create(subfolder_path, recursive = TRUE, showWarnings = FALSE)
  
  top_12 <- plot_data %>%
    group_by(Character) %>%
    summarise(total = sum(!!sym(component), na.rm = TRUE)) %>%
    slice_max(total, n = 12, with_ties = FALSE) %>% pull(Character)
  
  f1_1 <- ggplot(plot_data %>% filter(Character %in% top_12), aes(x = Chapter, y = !!sym(component))) +
    geom_area(fill = "#A35C5C", alpha = 0.7) +
    facet_wrap(~Character, ncol = 3, scales = "free_y") +
    theme_minimal() +
    labs(title = paste("FIGURE_1_1_", component, "_TRAJECTORIES.png"))
  ggsave(file.path(subfolder_path, paste0("FIGURE_1_1_", component, "_TRAJECTORIES.png")), f1_1, width = 10, height = 8)
  
  f1_2 <- plot_data %>%
    group_by(Character) %>%
    summarise(Value = sum(!!sym(component), na.rm = TRUE)) %>%
    ggplot(aes(x = reorder(Character, Value), y = Value)) +
    geom_bar(stat = "identity", fill = "#A35C5C") +
    coord_flip() +
    theme_minimal() +
    labs(title = paste("FIGURE_1_2_", component, "_MACRO_LANDSCAPE.png"))
  ggsave(file.path(subfolder_path, paste0("FIGURE_1_2_", component, "_MACRO_LANDSCAPE.png")), f1_2, width = 10, height = 10)
  
  f1_3 <- ggplot(plot_data, aes(x = Chapter, y = !!sym(component), fill = Character)) +
    geom_area(alpha = 0.8, color = "white", linewidth = 0.1) +
    theme_minimal() +
    labs(title = paste("FIGURE_1_3_", component, "_GEOMETRIC_MASS.png"), y = "Intensity") +
    theme(legend.position = "right")
  ggsave(file.path(subfolder_path, paste0("FIGURE_1_3_", component, "_GEOMETRIC_MASS.png")), f1_3, width = 14, height = 6)
  
  key_chars <- c("Jane", "Mr. Rochester", "St. John Rivers", "Mrs. Reed")
  f1_4 <- ggplot(plot_data %>% filter(Character %in% key_chars), aes(x = Chapter, y = !!sym(component), color = Character)) +
    geom_line(linewidth = 1) +
    facet_wrap(~Character, ncol = 1) +
    theme_minimal() +
    labs(title = paste("FIGURE_1_4_", component, "_TRAJECTORY_PANEL.png"))
  ggsave(file.path(subfolder_path, paste0("FIGURE_1_4_", component, "_TRAJECTORY_PANEL.png")), f1_4, width = 10, height = 8)
  
  f1_5 <- ggplot(plot_data %>% filter(Character %in% c("Jane", "Mr. Rochester")),
                 aes(x = Chapter, y = !!sym(component), color = Character)) +
    geom_line(alpha = 0.3) +
    geom_smooth(method = "loess", se = FALSE, span = 0.3) +
    theme_minimal() +
    labs(title = paste("FIGURE_1_5_", component, "_COVARIANCE.png"))
  ggsave(file.path(subfolder_path, paste0("FIGURE_1_5_", component, "_COVARIANCE.png")), f1_5, width = 8, height = 5)
  
  x_c <- component
  y_c <- if (x_c %in% c("I", "Total_Score")) "N" else "I"
  
  topology_data <- plot_data %>%
    group_by(Character) %>%
    summarise(x_val = sum(!!sym(x_c), na.rm = TRUE),
              y_val = sum(!!sym(y_c), na.rm = TRUE),
              total_score = x_val + y_val)
  
  f1_6 <- ggplot(topology_data, aes(x = x_val, y = y_val, size = total_score, color = total_score)) +
    geom_point(alpha = 0.7) +
    geom_text_repel(aes(label = Character), size = 3) +
    geom_vline(xintercept = median(topology_data$x_val), linetype = "dashed", color = "grey") +
    geom_hline(yintercept = median(topology_data$y_val), linetype = "dashed", color = "grey") +
    scale_color_viridis_c() +
    theme_minimal() +
    labs(title = paste("FIGURE_1_6_", x_c, "_TOPOLOGY_MAP.png"), x = paste("Accumulated", x_c), y = paste("Accumulated", y_c))
  ggsave(file.path(subfolder_path, paste0("FIGURE_1_6_", x_c, "_TOPOLOGY_MAP.png")), f1_6, width = 12, height = 10)
  
  f1_7 <- ggplot(topology_data %>% filter(Character != "Jane"),
                 aes(x = x_val, y = y_val, size = total_score, color = total_score)) +
    geom_point(alpha = 0.7) +
    geom_text_repel(aes(label = Character), size = 3) +
    geom_vline(xintercept = median(topology_data$x_val), linetype = "dashed", color = "grey") +
    geom_hline(yintercept = median(topology_data$y_val), linetype = "dashed", color = "grey") +
    scale_color_viridis_c() +
    coord_cartesian(xlim = c(0, quantile(topology_data$x_val, 0.8)),
                    ylim = c(0, quantile(topology_data$y_val, 0.8))) +
    theme_minimal() +
    labs(title = paste("FIGURE_1_7_", x_c, "_TOPOLOGY_MAP.png"), x = paste("Accumulated", x_c), y = paste("Accumulated", y_c))
  ggsave(file.path(subfolder_path, paste0("FIGURE_1_7_", x_c, "_TOPOLOGY_MAP.png")), f1_7, width = 12, height = 10)
}

pipeline_targets <- c("N", "C", "I", "A", "DC", "DN", "Total_Score")

for (comp in pipeline_targets) {
  cat(sprintf("Processing Riemann architectural mapping for target: %s\n", comp))
  generate_all_figures(comp)
}

cat("\nPipeline complete. Ghost lines filtered out, and figures refreshed cleanly.\n")
