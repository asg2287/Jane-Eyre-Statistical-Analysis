rm(list = ls())

required_packages <- c("tidyverse", "fs", "ggplot2", "ggrepel", "stats")
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg, quiet = TRUE)
  library(pkg, character.only = TRUE)
}


je_pct_dir   <- file.path(fs::path_home(), "Desktop", "Jane Eyre", "JE %")
input_file   <- file.path(je_pct_dir, "jane_eyre_row_percentages.csv")
output_plots <- file.path(je_pct_dir, "Plots_Output")

if (!dir.exists(output_plots)) dir.create(output_plots, recursive = TRUE)
if (!file.exists(input_file)) {
  stop(sprintf("[CRITICAL ERROR] Target percentage file missing: %s", input_file))
}


pct_data <- read_csv(input_file, show_col_types = FALSE)
colnames(pct_data) <- colnames(pct_data) %>% str_to_lower() %>% str_trim()


pct_data <- pct_data %>%
  rename(
    Chapter = matches("^chapter$|^ch$|^graph_chapter$")[1],
    Character = matches("^character$|^char$|^name$")[1]
  )


pct_data <- pct_data %>%
  rename(
    `N%`  = matches("^n%$|^pct_n$")[1],
    `DC%` = matches("^dc%$|^pct_dc$")[1],
    `C%`  = matches("^c%$|^pct_c$")[1],
    `I%`  = matches("^i%$|^pct_i$")[1],
    `DN%` = matches("^dn%$|^pct_dn$")[1],
    `A%`  = matches("^a%$|^pct_a$")[1]
  )


d2_col_match <- matches("^local_mahalanobis_sq$|^mahalanobis$|^d2$|^distance$", vars = colnames(pct_data))
if (length(d2_col_match) > 0) {
  pct_data <- pct_data %>% rename(D2 = all_of(d2_col_match[1]))
} else {
  pct_data$D2 <- rowSums(pct_data[, c("N%", "DC%", "C%", "I%", "DN%", "A%")], na.rm = TRUE) / 10
}


visual_data <- pct_data



cat("\nExecuting Workflow A: Generating Trajectory Scatter Graphics (Jane Included)...\n")

component_tags <- c("N%", "DC%", "C%", "I%", "DN%", "A%", "D2")
titles_a <- c(
  "N%" = "Name Mentions Share (N%)", "DC%" = "Discussion Share (DC%)",
  "C%" = "Communication Share (C%)", "I%"  = "Interiority Share (I%)",
  "DN%" = "Description Share (DN%)", "A%"  = "Action Share (A%)",
  "D2" = "Mahalanobis Distance Deviation Spectrum (D²)"
)


old_wd <- getwd()
setwd(output_plots)

for (comp in component_tags) {
  comp_data <- visual_data %>%
    dplyr::select(Chapter, Character, Score = all_of(comp)) %>%
    filter(Score > 0)
  
  is_pct <- grepl("%", comp)
  file_name <- sprintf("trajectory_%s_with_jane.png", gsub("%", "_percent", comp))
  y_axis_label <- if (is_pct) "Percentage Score" else "D² Metric"
  
  p_a <- ggplot(comp_data, aes(x = Chapter, y = Score, color = Character)) +
    geom_point(alpha = 0.8, size = 2.5, position = position_jitter(width = 0.2, height = 0)) +
    geom_text_repel(aes(label = Character), size = 3, max.overlaps = 12, box.padding = 0.3) +
    scale_x_continuous(breaks = seq(1, 38, by = 5)) +
    theme_minimal(base_size = 13) +
    labs(title = paste("Trajectory Profile:", titles_a[comp]), x = "Chapter", y = y_axis_label) +
    theme(legend.position = "none", panel.grid.minor = element_blank(), plot.title = element_text(face = "bold"))
  
  if (is_pct) p_a <- p_a + scale_y_continuous(labels = function(x) paste0(x, "%"))
  
  ggsave(filename = file_name, plot = p_a, width = 12, height = 7, dpi = 300)
}

setwd(old_wd)



cat("\nExecuting Workflow B: Processing Isometric Log-Ratios & Z-Scores (Jane Included)...\n")


X_raw <- visual_data %>%
  group_by(Character) %>%
  summarize(
    N = sum(`N%`, na.rm = TRUE), DC = sum(`DC%`, na.rm = TRUE),
    C = sum(`C%`, na.rm = TRUE), I = sum(`I%`, na.rm = TRUE),
    DN = sum(`DN%`, na.rm = TRUE), A = sum(`A%`, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  as.data.frame()

rownames(X_raw) <- X_raw$Character
pct_cols <- c("N", "DC", "C", "I", "DN")


pct_matrix <- as.matrix(X_raw[, c(pct_cols, "A")])
pct_matrix[pct_matrix <= 0] <- 0.01


ilr_transform <- function(X) {
  D <- ncol(X)
  logX <- log(X)
  res <- matrix(0, nrow = nrow(X), ncol = D - 1)
  for(i in 1:(D - 1)) {
    res[, i] <- sqrt(i / (i + 1)) * (rowMeans(logX[, 1:i, drop = FALSE]) - logX[, i + 1])
  }
  return(res)
}

characters_ilr <- ilr_transform(pct_matrix)
global_center  <- colMeans(characters_ilr)
cov_mat        <- cov(characters_ilr) + diag(1e-6, ncol(characters_ilr))
d2_scores      <- mahalanobis(characters_ilr, center = global_center, cov = solve(cov_mat))


final_d2_df <- data.frame(Character = rownames(X_raw), Architectural_D2 = round(d2_scores, 6))
write_csv(final_d2_df %>% arrange(desc(Architectural_D2)), file.path(je_pct_dir, "JaneEyre_Architectural_D2.csv"))



cat("\nExecuting Workflow C: Generating Flipped D2 Deviation Spectrum Chart (Jane Included)...\n")


old_wd <- getwd()
setwd(output_plots)


p_d2_spectrum <- ggplot(final_d2_df, aes(x = reorder(Character, Architectural_D2), y = Architectural_D2, fill = Architectural_D2)) +
  geom_bar(stat = "identity") + 
  scale_fill_gradientn(
    colors = c("#3b0f70", "#b13da1", "#fec287", "#fcfdbf"),
    name = "D² Distance"
  ) +
  coord_flip() + 
  theme_minimal(base_size = 11) + 
  labs(
    title = "Jane Eyre: Architectural Deviation Spectrum", 
    x = "Character", 
    y = "Squared Mahalanobis Distance (D²)"
  ) +
  theme(
    axis.text.y = element_text(size = 7), 
    plot.title = element_text(face = "bold", size = 13),
    legend.title = element_text(size = 9, face = "bold")
  )

ggsave(filename = "ARCHITECTURAL_DEVIATION_SPECTRUM_D2.pdf", plot = p_d2_spectrum, width = 9, height = 11, device = "pdf")



z_components <- list(
  "Name Mentions" = "N", "Discussion" = "DC", "Communication" = "C", 
  "Interiority" = "I", "Narrator Description" = "DN", "Action" = "A"
)

for (comp_name in names(z_components)) {
  target_col = z_components[[comp_name]]
  
  z_data <- data.frame(
    Character = rownames(X_raw), 
    Z = (X_raw[[target_col]] - mean(X_raw[[target_col]])) / sd(X_raw[[target_col]])
  ) %>% filter(!is.na(Z))
  
  p_z <- ggplot(z_data, aes(x = reorder(Character, Z), y = Z, fill = Z)) +
    geom_bar(stat = "identity") + 
    scale_fill_gradient2(low = "#3b0f70", mid = "#b13da1", high = "#fec287") +
    coord_flip() + 
    theme_minimal(base_size = 11) + 
    labs(title = paste("Component Profile Matrix:", comp_name), x = "Character Profile", y = "Standardized Z-Score") +
    theme(axis.text.y = element_text(size = 7), plot.title = element_text(face = "bold"))
  
  clean_filename_b <- sprintf("DEVIATION_SPECTRUM_%s.pdf", gsub(" ", "_", comp_name))
  ggsave(filename = clean_filename_b, plot = p_z, width = 9, height = 11, device = "pdf")
}


setwd(old_wd)

cat("\n==================================================================\n")
cat("SUCCESS: All pipelines completed!\n")
cat(sprintf("Target Path Workspace: %s\n", output_plots))
cat("==================================================================\n")
