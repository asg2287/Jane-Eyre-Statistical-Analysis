
library(fmsb)
library(dplyr)


data_path <- "/Users/ale/Desktop/JE Clustering/test3_functional_tiers.csv"
char_data <- read.csv(data_path)


hexagon_proportions <- char_data %>%
  group_by(KMeans_Cluster) %>%
  summarize(
    N  = mean(N, na.rm = TRUE),
    C  = mean(C, na.rm = TRUE),
    I  = mean(I, na.rm = TRUE),
    A  = mean(A, na.rm = TRUE),
    DC = mean(DC, na.rm = TRUE),
    DN = mean(DN, na.rm = TRUE),
    Total = mean(TOTAL_SCORES, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  mutate(across(N:DN, ~ (. / Total) * 100)) %>%
  dplyr::select(N, C, I, A, DC, DN)


max_pct <- 35 
radar_df <- rbind(
  data.frame(N=max_pct, C=max_pct, I=max_pct, A=max_pct, DC=max_pct, DN=max_pct),
  data.frame(N=0, C=0, I=0, A=0, DC=0, DN=0),
  as.data.frame(hexagon_proportions)
)


pdf("/Users/ale/Desktop/JE Clustering/figure2_final_with_legend.pdf", width=9, height=8)
par(mar=c(2, 2, 4, 2))

radarchart(
  radar_df, 
  axistype = 1, 
  seg = 7, 
  caxislabels = c("0%", "5%", "10%", "15%", "20%", "25%", "30%", "35%"),
  pcol = c("#f39c12", "#27ae60", "#e74c3c"), 
  pfcol = c("#f39c1280", "#27ae6080", "#e74c3c80"),
  plwd = 3, 
  cglcol = "gray70",
  title = "Figure 2.2: Proportional Metric Topology",
  vlabels = c("Name Mentions (N)", "Communication (C)", "Interiority (I)", 
              "Action (A)", "Discussion of Character by Others (DC)", "Description by Narrator (DN)")
)

legend("topright", 
       legend = c("K1", "K2", "K3"), 
       col = c("#f39c12", "#27ae60", "#e74c3c"), 
       pch = 20, bty = "n", pt.cex = 2, cex = 1)

dev.off()
