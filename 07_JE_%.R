rm(list = ls())

required_packages <- c("tidyverse", "fs")
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg, quiet = TRUE)
  library(pkg, character.only = TRUE)
}

desktop_path <- file.path(fs::path_home(), "Desktop")
input_tagging_file <- file.path(desktop_path, "JaneEyreTagging_January11 (2).csv")
clustering_file     <- file.path(desktop_path, "Jane Eyre", "JE Clustering", "test3_functional_tiers.csv")

component_cols <- c("N", "DC", "C", "I", "DN", "A")
pct_cols <- paste0(component_cols, "%")

cat("Executing Task 1: Processing row-level tagging profiles...\n")

if (!file.exists(input_tagging_file)) {
  stop(sprintf("[ERROR] Input tagging file missing at: %s", input_tagging_file))
}

tagging_df <- read_csv(input_tagging_file, show_col_types = FALSE) %>%
  dplyr::select(-matches("^FID$|^B$"))

row_percentage_table <- tagging_df %>%
  mutate(across(all_of(component_cols), as.numeric, .names = "num_{.col}")) %>%
  mutate(Row_Total = rowSums(across(starts_with("num_")), na.rm = TRUE)) %>%
  mutate(
    across(
      all_of(component_cols),
      ~ if_else(Row_Total > 0, (as.numeric(.x) / Row_Total) * 100, 0),
      .names = "{.col}%"
    )
  ) %>%
  dplyr::select(-starts_with("num_"), -Row_Total)


row_output_path <- file.path(desktop_path, "jane_eyre_row_percentages.csv")
write_csv(row_percentage_table, row_output_path)
cat(sprintf(" -> Task 1 Complete. Saved (%d rows) to: %s\n\n", nrow(row_percentage_table), row_output_path))


cat("Executing Task 2: Compiling holistic character percentage profiles...\n")

if (!file.exists(clustering_file)) {
  stop(sprintf("[ERROR] Clustering file missing at: %s", clustering_file))
}


clustering_df <- read_csv(clustering_file, show_col_types = FALSE) %>%
  dplyr::select(character:TOTAL_SCORES)


found_components <- intersect(component_cols, colnames(clustering_df))


holistic_table <- clustering_df %>%
  group_by(character) %>%
  summarise(
    across(all_of(found_components), sum, na.rm = TRUE),
    TOTAL_SCORES = sum(TOTAL_SCORES, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    across(
      all_of(found_components),
      ~ if_else(TOTAL_SCORES > 0, (.x / TOTAL_SCORES) * 100, 0),
      .names = "{.col}%"
    )
  )


holistic_output_path <- file.path(desktop_path, "Jane Eyre", "JE Clustering", "jane_eyre_holistic_percentages.csv")
write_csv(holistic_table, holistic_output_path)
cat(sprintf(" -> Task 2 Complete. Saved (%d unique characters) to: %s\n", nrow(holistic_table), holistic_output_path))

cat("\n==================================================================\n")
cat("SUCCESS: Both percentage matrix pipelines completed successfully!\n")
cat("==================================================================\n")
