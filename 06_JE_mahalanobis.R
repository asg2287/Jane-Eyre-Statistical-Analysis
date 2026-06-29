
rm(list = ls())

required_packages <- c("tidyverse", "MASS")
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg, quiet = TRUE)
  library(pkg, character.only = TRUE)
}


output_dir <- "/Users/ale/Desktop/"
input_file <- "/Users/ale/Downloads/JaneEyreTagging_January11.csv"

if (!file.exists(input_file)) {
  stop(sprintf("[CRITICAL ERROR] Target input file missing: %s", input_file))
}


raw_data <- read_csv(input_file) %>%
  mutate(CHARACTER = str_to_title(str_trim(CHARACTER)))

component_tags <- c("N", "DC", "C", "I", "DN", "A")


structured_long <- raw_data %>%
  group_by(CHAPTER, CHARACTER) %>%
  summarize(
    N  = sum(N, na.rm = TRUE),
    DC = sum(DC, na.rm = TRUE),
    C  = sum(C, na.rm = TRUE),
    I  = sum(I, na.rm = TRUE),
    DN = sum(DN, na.rm = TRUE),
    A  = sum(A, na.rm = TRUE),
    .groups = 'drop'
  )


structured_long$Total_Score <- rowSums(structured_long[, component_tags])


structured_long <- structured_long %>% filter(Total_Score > 0)


calc_matrix <- structured_long %>% dplyr::select(all_of(component_tags))

center_vector <- colMeans(calc_matrix, na.rm = TRUE)
covariance_matrix <- cov(calc_matrix, use = "pairwise.complete.obs")


if (det(covariance_matrix) == 0) {
  diag(covariance_matrix) <- diag(covariance_matrix) + 1e-6
}


structured_long$Local_Mahalanobis_Sq <- mahalanobis(calc_matrix, center = center_vector, cov = covariance_matrix)

final_output <- structured_long %>%
  mutate(
    Volume = case_when(
      CHAPTER <= 15 ~ 1,
      CHAPTER <= 26 ~ 2,
      TRUE ~ 3
    ),
    Graph_Chapter = CHAPTER
  ) %>%
  rename(Chapter = CHAPTER, Character = CHARACTER) %>%
 
  dplyr::select(Volume, Chapter, Graph_Chapter, Character, Local_Mahalanobis_Sq, Total_Score, N, DC, C, I, DN, A) %>%
  
  arrange(Chapter, desc(Local_Mahalanobis_Sq))


write_csv(final_output, file.path(output_dir, "jane_eyre_mahalanobis_TOTAL_SCORES.csv"))


for(metric in component_tags) {
  component_sub_matrix <- final_output %>%
    dplyr::select(Volume, Chapter, Graph_Chapter, Character, Local_Mahalanobis_Sq, !!sym(metric)) %>%
    arrange(Chapter, desc(Local_Mahalanobis_Sq))
  
  file_name <- sprintf("jane_eyre_mahalanobis_component_%s.csv", metric)
  write_csv(component_sub_matrix, file.path(output_dir, file_name))
}

cat("\n==================================================================\n")
cat("SUCCESS: All 7 Jane Eyre Trajectory matrices successfully compiled!\n")
cat(sprintf("Files exported cleanly to Desktop: /Users/ale/Desktop/\n"))
cat("==================================================================\n")
