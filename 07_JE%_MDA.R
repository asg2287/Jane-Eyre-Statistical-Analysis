required_packages <- c("MASS", "ggplot2", "compositions", "tidyr", "stringr", "fs")
new_packages <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]
if(length(new_packages)) install.packages(new_packages, repos = "https://cloud.r-project.org")

library(MASS); library(ggplot2); library(compositions); library(tidyr); library(stringr)


je_pct_dir <- "/Users/ale/Desktop/Jane Eyre/JE %"
input_file <- file.path(je_pct_dir, "jane_eyre_row_percentages.csv")

if (!file.exists(input_file)) {
  stop(sprintf("[CRITICAL ERROR] Target percentage file missing: %s", input_file))
}

data_raw <- read.csv(input_file, stringsAsFactors = FALSE)
colnames(data_raw) <- colnames(data_raw) %>% str_to_lower() %>% str_trim()

colnames(data_raw)[str_detect(colnames(data_raw), "^character$|^char$|^name$")] <- "character"

n_col  <- colnames(data_raw)[str_detect(colnames(data_raw), "^n[%.\\s]?")][1]
dc_col <- colnames(data_raw)[str_detect(colnames(data_raw), "^dc[%.\\s]?")][1]
c_col  <- colnames(data_raw)[str_detect(colnames(data_raw), "^c[%.\\s]?")][1]
i_col  <- colnames(data_raw)[str_detect(colnames(data_raw), "^i[%.\\s]?")][1]
dn_col <- colnames(data_raw)[str_detect(colnames(data_raw), "^dn[%.\\s]?")][1]
a_col  <- colnames(data_raw)[str_detect(colnames(data_raw), "^a[%.\\s]?")][1]

pct_cols <- c(n_col, dc_col, c_col, i_col, dn_col, a_col)

data_wide <- aggregate(
  data_raw[, pct_cols], 
  by = list(character = data_raw$character), 
  FUN = sum, 
  na.rm = TRUE
)


exclude_chars <- c("") 
data_wide <- data_wide[!(data_wide$character %in% exclude_chars), ]

row_totals <- rowSums(data_wide[, pct_cols], na.rm = TRUE)
data_wide  <- data_wide[row_totals > 0, ]
row_totals <- row_totals[row_totals > 0]
data_wide[, pct_cols] <- data_wide[, pct_cols] / row_totals

colnames(data_wide)[colnames(data_wide) %in% pct_cols] <- c("N", "DC", "C", "I", "DN", "A")
model_cols <- c("N", "DC", "C", "I", "DN", "A")


tier_lookup_path <- "/Users/ale/Desktop/Jane Eyre/JE Clustering/test3_functional_tiers.csv"

if (!file.exists(tier_lookup_path)) {
  stop(sprintf("[CRITICAL ERROR] Tier configuration file missing at: %s", tier_lookup_path))
}

tier_lookup <- read.csv(tier_lookup_path, stringsAsFactors = FALSE)


lookup_char_col <- colnames(tier_lookup)[str_detect(tolower(colnames(tier_lookup)), "character|char|name")][1]
lookup_tier_col <- colnames(tier_lookup)[str_detect(tolower(colnames(tier_lookup)), "kmeans_cluster")][1]

if (is.na(lookup_tier_col)) {
  stop("[CRITICAL ERROR] Could not find the 'KMeans_Cluster' column inside your test3 file.")
}


data_wide$Tier <- "K3"

data_wide$clean_char_name <- data_wide$character %>% str_to_lower() %>% str_trim()
tier_lookup$clean_lookup_name <- tier_lookup[[lookup_char_col]] %>% str_to_lower() %>% str_trim()


raw_cluster_vals <- str_trim(as.character(tier_lookup[[lookup_tier_col]]))
tier_lookup$clean_tier_val <- ifelse(
  str_detect(raw_cluster_vals, "^[123]$"), 
  paste0("K", raw_cluster_vals), 
  str_to_upper(raw_cluster_vals)
)


tier_lookup <- tier_lookup[!is.na(tier_lookup$clean_lookup_name) & tier_lookup$clean_lookup_name != "", ]

for (i in 1:nrow(tier_lookup)) {
  target_pattern <- tier_lookup$clean_lookup_name[i]
  target_tier    <- tier_lookup$clean_tier_val[i]
  
  matched_rows <- grepl(target_pattern, data_wide$clean_char_name, fixed = TRUE)
  if (any(matched_rows)) {
    data_wide$Tier[matched_rows] <- target_tier
  }
}


data_wide$clean_char_name <- NULL


data_wide$Tier <- factor(data_wide$Tier, levels = c("K1", "K2", "K3"))


cat("\n--- DATA PROFILE MATCH CONFIRMATION ---\n")
print(table(data_wide$Tier, useNA = "always"))
cat("\n--- VERIFIED K1 & K2 HIGH-DENSITY CHARACTERS FOUND ---\n")
print(subset(data_wide, Tier %in% c("K1", "K2"))[, c("character", "Tier")])
cat("--------------------------------------------\n")


eps <- 1e-6
comp_matrix <- data_wide[, model_cols]
comp_matrix[comp_matrix == 0] <- eps
comp_acomp <- acomp(comp_matrix)
ilr_data <- as.data.frame(ilr(comp_acomp))
colnames(ilr_data) <- paste0("ILR_", 1:ncol(ilr_data))


mda_ready <- cbind(ilr_data, Tier = data_wide$Tier, Character = data_wide$character)


mda_model <- lda(Tier ~ ., 
                 data = mda_ready[, c("ILR_1", "ILR_2", "ILR_3", "ILR_4", "ILR_5", "Tier")],
                 prior = c(1/3, 1/3, 1/3))

mda_values <- predict(mda_model)
trace_variance <- (mda_model$svd)^2 / sum((mda_model$svd)^2)


plot_mda <- cbind(as.data.frame(mda_values$x), Tier = mda_ready$Tier, Character = mda_ready$Character)

mda_plot <- ggplot(plot_mda, aes(x = LD1, y = LD2, color = Tier)) +
  geom_point(size = 3, alpha = 0.8) +
  geom_text(aes(label = Character), vjust = -0.8, size = 2.5, check_overlap = TRUE, show.legend = FALSE) +
  labs(
    title = "Multiple Discriminant Analysis (MDA) of Jane Eyre Cast",
    subtitle = paste0("Canonical Space Projection | LD1: ", round(trace_variance[1]*100, 1), 
                      "%, LD2: ", round(trace_variance[2]*100, 1), "%"),
    x = "First Discriminant Function (LD1)",
    y = "Second Discriminant Function (LD2)"
  ) +
  scale_color_brewer(palette = "Set1") +
  theme_minimal()


old_wd <- getwd()
setwd(je_pct_dir)

ggsave("JANE_EYRE_MDA_SPACE.pdf", plot = mda_plot, width = 9, height = 7, device = "pdf")

output_predictions <- data.frame(
  Character = plot_mda$Character,
  Assigned_Tier = plot_mda$Tier,
  Predicted_Tier = mda_values$class,
  Posterior_Prob = round(apply(mda_values$posterior, 1, max), 4)
)
write.csv(output_predictions, "JANE_EYRE_MDA_Report.csv", row.names = FALSE)

setwd(old_wd)

cat("MDA processing completely verified. Check updated PDF outputs.\n")
