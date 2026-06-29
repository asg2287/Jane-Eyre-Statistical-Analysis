rm(list = ls())
> 
> library(ggplot2)
> library(reshape2)
> library(tidyr)
> library(stringr)
> 
> je_pct_dir <- "/Users/ale/Desktop/Jane Eyre/JE %"
> input_file <- file.path(je_pct_dir, "jane_eyre_row_percentages.csv")
> total_ch   <- 38 
>
> data_raw <- read.csv(input_file, stringsAsFactors = FALSE)
> 
> colnames(data_raw) <- colnames(data_raw) %>% str_to_lower() %>% str_trim()
> colnames(data_raw)[str_detect(colnames(data_raw), "^chapter$|^ch$|^graph_chapter$")] <- "chapter"
> colnames(data_raw)[str_detect(colnames(data_raw), "^character$|^char$|^name$")]     <- "character"
> 
> n_col  <- colnames(data_raw)[str_detect(colnames(data_raw), "^n[%.\\s]?")]
> dc_col <- colnames(data_raw)[str_detect(colnames(data_raw), "^dc[%.\\s]?")]
> c_col  <- colnames(data_raw)[str_detect(colnames(data_raw), "^c[%.\\s]?")]
> i_col  <- colnames(data_raw)[str_detect(colnames(data_raw), "^i[%.\\s]?")]
> dn_col <- colnames(data_raw)[str_detect(colnames(data_raw), "^dn[%.\\s]?")]
> a_col  <- colnames(data_raw)[str_detect(colnames(data_raw), "^a[%.\\s]?")]
> 
> pct_cols <- c(n_col[1], dc_col[1], c_col[1], i_col[1], dn_col[1], a_col[1])
> 
> all_chars <- unique(data_raw$character)
> riemann_matrix <- matrix(0, nrow = length(all_chars), ncol = total_ch,
+                          dimnames = list(all_chars, paste0("Ch_", 1:total_ch)))
> 
> for (char in all_chars) {
+   cum_auc <- 0
+   char_data <- subset(data_raw, character == char)
+   
+   for (ch in 1:total_ch) {
+     rows <- subset(char_data, chapter == ch)
+     if(nrow(rows) > 0) {
+
+       intensity <- sum(sapply(rows[, pct_cols, drop = FALSE], as.numeric), na.rm = TRUE)
+     } else {
+       intensity <- 0
+     }
+     cum_auc <- cum_auc + intensity
+     riemann_matrix[char, ch] <- cum_auc
+   }
+ }
> 
>
> plot_data <- melt(riemann_matrix)
> colnames(plot_data) <- c("Character", "Chapter", "Cumulative_AUC")
> plot_data$Chapter <- as.numeric(gsub("Ch_", "", plot_data$Chapter))
> 

> top_chars <- names(sort(riemann_matrix[, total_ch], decreasing = TRUE)[1:12])
> plot_data <- subset(plot_data, Character %in% top_chars)
> 

> full_plot <- ggplot(plot_data, aes(x = Chapter, y = Cumulative_AUC, color = Character)) +
+   geom_line(linewidth = 1) +
+   scale_x_continuous(breaks = seq(0, total_ch, by = 20), limits = c(0, total_ch)) +
+   labs(
+     title = "Jane Eyre: Structural Trajectories",
+     x = "Chapter", 
+     y = "Cumulative Structural Mass (AUC)"
+   ) +
+   theme_minimal() +
+   theme(
+     panel.grid.minor = element_blank(),
+     plot.title = element_text(hjust = 0, face = "plain", size = 12),
+     legend.title = element_text(size = 10)
+   )
> 
>
> old_wd <- getwd()
> setwd(je_pct_dir)
> ggsave("JANE_EYRE_RIEMANN_TRAJECTORIES.pdf", full_plot, width = 11, height = 7, device = "pdf")
> setwd(old_wd)
> 
> cat("\nDone! Full chapter volumes integrated.\n")
>
