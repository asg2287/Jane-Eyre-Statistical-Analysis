
library(tidyverse)


raw_data <- read_csv("/Users/ale/Downloads/JaneEyreTagging_January11.csv")

master_full_data <- raw_data %>%
  group_by(CHARACTER) %>%
  summarise(
    N  = sum(N, na.rm = TRUE),
    DC = sum(DC, na.rm = TRUE),
    C  = sum(C, na.rm = TRUE),
    I  = sum(I, na.rm = TRUE),
    DN = sum(DN, na.rm = TRUE),
    A  = sum(A, na.rm = TRUE)
  ) %>%
  mutate(TOTAL_SCORE = N + DC + C + I + DN + A) %>%
  arrange(desc(TOTAL_SCORE))


write_csv(master_full_data, "/Users/ale/Desktop/JANE_EYRE_FULL_NETWORK_MASTER_DATA.csv")


presence_mat <- raw_data %>%
  filter(N > 0) %>%
  group_by(CHAPTER, CHARACTER) %>%
  summarise(present = 1, .groups = 'drop') %>%
  pivot_wider(names_from = CHARACTER, values_from = present, values_fill = 0)


calc_jp_export <- function(mat, charX, charY, profile) {
  n <- nrow(mat)

  vX <- mat[[charX]]; vY <- mat[[charY]]
  
  p11 <- sum(vX == 1 & vY == 1) / n
  p10 <- sum(vX == 1 & vY == 0) / n
  p01 <- sum(vX == 0 & vY == 1) / n
  p00 <- sum(vX == 0 & vY == 0) / n
  
  tibble(
    Comparison_Pair = paste(charX, "vs", charY),
    Analytical_Model = profile,
    P_11_Both_Present = p11,
    P_10_CharX_Only   = p10,
    P_01_CharY_Only   = p01,
    P_00_Both_Absent  = p00,
    Diagnostic_Index  = ifelse(profile == "Spatial Segregation", 
                               p10 + p01, 
                               p11 / (p11 + p01))
  )
}


jp_full_output <- bind_rows(
  calc_jp_export(presence_mat, "Jane", "Mr. Rochester", "Alignment"),
  calc_jp_export(presence_mat, "Jane", "St. John Rivers", "Polarization"),
  calc_jp_export(presence_mat, "Jane", "Mrs. Reed", "Polarization")
)


write_csv(jp_full_output, "/Users/ale/Desktop/JANE_EYRE_JOINT_PROBABILITIES.csv")

cat("\n==================================================================\n")
cat("SUCCESS: Jane Eyre extraction complete.\n")
cat(" -> /Users/ale/Desktop/JANE_EYRE_FULL_NETWORK_MASTER_DATA.csv\n")
cat(" -> /Users/ale/Desktop/JANE_EYRE_JOINT_PROBABILITIES.csv\n")
cat("==================================================================\n")
