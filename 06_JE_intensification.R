
rm(list = ls())


required_packages <- c("tidyverse", "MASS", "cluster", "ggrepel", "reshape2", "fs")
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg, quiet = TRUE)
  library(pkg, character.only = TRUE)
}


desktop_path <- file.path(fs::path_home(), "Desktop")


generate_component_analysis <- function(component_code, component_full_name, file_path, desktop_dir) {
  
  message(sprintf("Processing System: %s (%s)", component_full_name, component_code))
  
  target_folder_name <- sprintf("%s_Intensification", component_code)
  output_directory <- file.path(desktop_dir, target_folder_name)
  if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)
  
 
  df <- read_csv(file_path, show_col_types = FALSE)
  

  if (component_code == "TOTAL") {
    df_mapped <- df %>% rename(TargetValue = Total_Score)
  } else {
    df_mapped <- df %>% rename(TargetValue = !!sym(component_code))
  }
  

  all_characters <- unique(df_mapped$Character)
  max_chapters <- max(df_mapped$Chapter)
  
  timeline_base <- df_mapped %>%
    group_by(Character, Chapter, Volume) %>% 
    summarise(
      Distance = max(Local_Mahalanobis_Sq, na.rm = TRUE), 
      InteractionScore = sum(TargetValue, na.rm = TRUE),
      .groups = 'drop'
    ) %>%
    complete(Character = all_characters, Chapter = 1:max_chapters, fill = list(Distance = 0, InteractionScore = 0)) %>%
    mutate(Volume = factor(case_when(
      Chapter <= 15 ~ "VOLUME I",
      Chapter <= 26 ~ "VOLUME II",
      TRUE ~ "VOLUME III"
    ), levels = c("VOLUME I", "VOLUME II", "VOLUME III")))


  fig_figure1 <- ggplot(timeline_base, aes(x = Chapter, y = Distance, color = Volume)) +
    geom_jitter(aes(size = InteractionScore), alpha = 0.6, width = 0.2) +
    scale_color_manual(values = c("#2c3e50", "#16a085", "#2980b9")) +
    scale_size_continuous(range = c(1, 6), name = "Interaction Score") +
    geom_text_repel(data = dplyr::filter(timeline_base, Distance > quantile(Distance, 0.95)), 
                    aes(label = Character), size = 2.5, color = "black", max.overlaps = 10) +
    labs(
      title = sprintf("Figure 1: Macro-Systemic Outlier Scatter Matrix - Focus: %s", component_full_name),
      subtitle = sprintf("Overall Structural Deviations by Narrative Progression across Volumes (%s)", component_code),
      x = "Continuous Timeline Chapters", y = "Mahalanobis System Distance"
    ) +
    theme_minimal() +
    theme(legend.position = "right", plot.title = element_text(face = "bold"))

  ggsave(file.path(output_directory, sprintf("%s_figure1.pdf", component_code)), plot = fig_figure1, width = 11, height = 5.5)


  fig_figure2 <- ggplot(timeline_base, aes(x = Chapter, y = Distance, size = InteractionScore, color = InteractionScore)) +
    geom_point(alpha = 0.75) +
    facet_grid(. ~ Volume, scales = "free_x", space = "free") +
    scale_color_gradient(low = "#1c2833", high = "#c0392b", name = "Total Scale Metric") +
    scale_size_continuous(range = c(1, 5.5), name = "Total Scale Metric") +
    geom_text_repel(data = dplyr::filter(timeline_base, Distance > quantile(Distance, 0.98)), 
                    aes(label = Character), size = 3, fontface = "bold", color = "black", max.overlaps = 15) +
    labs(
      title = sprintf("Figure 2: Micro-Contextual Structural Outliers - Focus: %s", component_full_name),
      subtitle = sprintf("Inter-Chapter Mahalanobis Distance Metrics across Volume Segments (%s)", component_code),
      x = "Sequential Text Narrative Timeline", y = "Local Mahalanobis Distance Squared (D2)"
    ) +
    theme_bw() + 
    theme(strip.background = element_blank(), strip.text = element_text(face = "bold", size = 11),
          legend.position = "bottom", panel.grid.minor = element_blank())
  
  ggsave(file.path(output_directory, sprintf("%s_figure2.pdf", component_code)), plot = fig_figure2, width = 11, height = 5.5)
  

  top_heatmap_chars <- timeline_base %>%
    group_by(Character) %>%
    summarise(MaxD = max(Distance)) %>%
    top_n(15, wt = MaxD) %>% pull(Character)

  heatmap_data <- timeline_base %>% dplyr::filter(Character %in% top_heatmap_chars)
  
  fig_intensification <- ggplot(heatmap_data, aes(x = Chapter, y = factor(Character, levels = rev(top_heatmap_chars)), fill = Distance)) +
    geom_tile(color = "white", linewidth = 0.1) +
    facet_grid(. ~ Volume, scales = "free_x", space = "free") +
    scale_fill_gradient(low = "#ffffff", high = "#78281f", name = "D2 Variance") +
    labs(
      title = sprintf("Figure 3: Global Narrative Intensification Heatmap Matrix - Focus: %s", component_full_name),
      subtitle = sprintf("Continuous Chapter Scope Tracking Structural Network Deviations (%s)", component_code),
      x = "Continuous Narrative Timeline", y = "Network Character Profile"
    ) +
    theme_bw() +
    theme(
      axis.text.y = element_text(size = 8, color = "black"),
      axis.text.x = element_text(size = 8, color = "black"),
      strip.background = element_rect(fill = "#eaeded"),
      strip.text = element_text(face = "bold", size = 10),
      panel.grid = element_blank(), legend.position = "right"
    )
  
  ggsave(file.path(output_directory, sprintf("%s_figure3.pdf", component_code)), plot = fig_intensification, width = 10.5, height = 7.5)
  

  fig_figure4 <- ggplot(timeline_base, aes(x = Volume, y = Distance, fill = Volume)) +
    geom_boxplot(outlier.color = "#c0392b", outlier.size = 2, width = 0.45, alpha = 0.85) +
    scale_fill_manual(values = c("#7f8c8d", "#34495e", "#bb8fce")) +
    labs(
      title = sprintf("Figure 4: Structural Outlier Distribution Profiling - Focus: %s", component_full_name),
      subtitle = sprintf("Network Variance and Mathematical Anomaly Spikes (%s)", component_code),
      x = "Jane Eyre Novel Volume Segments", y = "Local Mahalanobis Distance (D2)"
    ) +
    theme_classic() + 
    theme(legend.position = "none", plot.title = element_text(face = "bold", size = 11))
  
  ggsave(file.path(output_directory, sprintf("%s_figure4.pdf", component_code)), plot = fig_figure4, width = 7, height = 4.5)
  

  top_20_data <- timeline_base %>%
    group_by(Character) %>%
    summarise(CumulativeImpact = sum(Distance, na.rm = TRUE), .groups = 'drop') %>%
    dplyr::filter(CumulativeImpact > 0) %>%
    top_n(20, wt = CumulativeImpact) %>%
    arrange(desc(CumulativeImpact))
  
  fig_top20 <- ggplot(top_20_data, aes(x = CumulativeImpact, y = reorder(Character, CumulativeImpact), fill = CumulativeImpact)) +
    geom_bar(stat = "identity", alpha = 0.9) +
    scale_fill_gradient(low = "#34495e", high = "#c0392b", name = "Cumulative Impact") +
    labs(
      title = sprintf("Figure 5: Isolated Top Episodes of Destabilization - Focus: %s", component_full_name),
      subtitle = sprintf("Sorted by Cumulative Character System Impact Matrix (%s)", component_code),
      x = "Cumulative Intensification Index Summary Score", y = "Character Identifier Profile"
    ) +
    theme_bw() +
    theme(plot.title = element_text(face = "bold", size = 11), legend.position = "right")
  
  ggsave(file.path(output_directory, sprintf("%s_figure5.pdf", component_code)), plot = fig_top20, width = 8, height = 4.5)


  final_csv_output <- timeline_base %>%
    dplyr::select(Chapter, Character, Distance) %>%
    pivot_wider(names_from = Character, values_from = Distance, values_fill = 0)
  
  csv_dest_path <- file.path(desktop_dir, sprintf("intensification_matrix_Component_%s.csv", component_code))
  write_csv(final_csv_output, csv_dest_path)
  
  message(paste("[SUCCESS] Matrix output compiled at endpoint:", csv_dest_path))
}


components_map <- list(
  "N"     = "Character Name Mentions",
  "DC"    = "Discussion of Character by Others",
  "C"     = "Direct Character Communication",
  "I"     = "Character Interiority Space",
  "DN"    = "Description by Narrator",
  "A"     = "Physical Character Actions",
  "TOTAL" = "Master Complete Network Total Scores"
)

for (code in names(components_map)) {
  if (code == "TOTAL") {
    target_file <- file.path(desktop_path, "jane_eyre_mahalanobis_TOTAL_SCORES.csv")
  } else {
    target_file <- file.path(desktop_path, sprintf("jane_eyre_mahalanobis_component_%s.csv", code))
  }
  
  if (file.exists(target_file)) {
    generate_component_analysis(code, components_map[[code]], target_file, desktop_path)
  } else {
    warning(sprintf("Skipping Component Code %s: Target file not found.", code))
  }
}

message("\n==================================================================")
message("SUCCESS: All 7 Jane Eyre Intensification Subsystems Generated Safely!")
message("==================================================================")
