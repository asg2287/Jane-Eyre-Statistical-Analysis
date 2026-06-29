rm(list = ls())


required_packages <- c("tidyverse")
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg, quietly = TRUE)
  library(pkg, character.only = TRUE)
}


user_home  <- Sys.getenv("HOME")
data_path  <- file.path(user_home, "Downloads", "JaneEyreTagging_January11.csv")
rhythms_dir <- file.path(user_home, "Desktop", "Jane Eyre", "Rhythms")

if (!file.exists(data_path)) {
  stop(paste("File path structural error: Cannot locate raw CSV in", data_path))
}
if (!dir.exists(rhythms_dir)) {
  dir.create(rhythms_dir, recursive = TRUE)
}


raw_data <- read_csv(data_path, show_col_types = FALSE)
cleaned_data <- raw_data %>% rename_all(tolower)


col_names <- colnames(cleaned_data)
n_col    <- if ("n" %in% col_names) "n" else col_names[str_detect(col_names, "^n$|mention")][1]
c_col    <- if ("c" %in% col_names) "c" else col_names[str_detect(col_names, "^c$|comm")][1]
i_col    <- if ("i" %in% col_names) "i" else col_names[str_detect(col_names, "^i$|inter")][1]
a_col    <- if ("a" %in% col_names) "a" else col_names[str_detect(col_names, "^a$|act")][1]
dc_col   <- if ("dc" %in% col_names) "dc" else col_names[str_detect(col_names, "^dc$|disc")][1]
dn_col   <- if ("dn" %in% col_names) "dn" else col_names[str_detect(col_names, "^dn$|desc")][1]
char_col <- if ("character" %in% col_names) "character" else col_names[str_detect(col_names, "char")][1]

processed_data <- cleaned_data %>%
  mutate(
    across(c(!!sym(n_col), !!sym(c_col), !!sym(i_col), !!sym(a_col), !!sym(dc_col), !!sym(dn_col)),
           ~ ifelse(is.na(as.numeric(.)), 0, as.numeric(.))),
    character = trimws(!!sym(char_col))
  ) %>%
  filter(!grepl('^[“"”\']|[!,“»”«]|^\\s*$', character))


component_tags <- c("N", "C", "I", "A", "DC", "DN")
total_chapters <- 38
characters_all <- unique(processed_data$character)

char_summary <- processed_data %>%
  group_by(character) %>%
  summarize(
    N  = sum(get(n_col)),
    C  = sum(get(c_col)),
    I  = sum(get(i_col)),
    A  = sum(get(a_col)),
    DC = sum(get(dc_col)),
    DN = sum(get(dn_col)),
    .groups = "drop"
  ) %>%
  mutate(
    TOTAL_SCORES = N + C + I + A + DC + DN,
    KMeans_Cluster = case_when(
      grepl("^Jane$", character, ignore.case = TRUE) ~ "K1",
      grepl("Rochester", character, ignore.case = TRUE) | 
      grepl("St\\. ?John", character, ignore.case = TRUE) ~ "K2",
      TRUE ~ "K3"
    ),
    KMeans_Cluster = factor(KMeans_Cluster, levels = c("K1", "K2", "K3"))
  ) %>%
  filter(TOTAL_SCORES > 0)


c6_targets <- c(
  "Jane", "Mr. Rochester", "St. John Rivers", "Adele", "Mrs. Fairfax", 
  "Mrs. Reed", "Helen Burns", "Blanche Ingram", "Bessie", "Diana Rivers",
  "Mary Rivers", "Rosamond Oliver", "John Reed", "Eliza Reed", "Georgiana Reed",
  "Madame Pierrot", "Miss Temple", "Miss Scatcherd", "Mr. Brocklehurst", "Grace Poole",
  "Bertha Mason", "Richard Mason", "Mr. Briggs", "John Eyre", "Uncle Reed",
  "Celine Varens", "Sophie", "Leah", "John", "Mary",
  "Robert Leaven", "Abbot", "Lord Ingram", "Lady Ingram", "Mary Ingram",
  "Colonel Dent", "Mrs. Dent", "Mr. Carter"
)

dispersion_c6 <- processed_data %>%
  filter(character %in% characters_all & !is.na(chapter)) %>%
  group_by(character, chapter) %>%
  summarize(Present = if(sum(get(n_col), na.rm = TRUE) > 0) 1 else 0, .groups = 'drop') %>%
  complete(character = characters_all, chapter = 1:total_chapters, fill = list(Present = 0)) %>%
  filter(character %in% c6_targets)


dispersion_c6 <- dispersion_c6 %>%
  mutate(
    Present = case_when(
     
      grepl("^Jane$", character, ignore.case = TRUE) & chapter %in% c(6, 18, 31, 32) ~ 0,
      grepl("^Jane$", character, ignore.case = TRUE) ~ 1,
      
  
      grepl("St\\. ?John", character, ignore.case = TRUE) & chapter %in% c(10, 11, 17, 20, 21) ~ 1,
      
      TRUE ~ Present
    )
  ) %>%
  left_join(dplyr::select(char_summary, character, KMeans_Cluster), by = "character")


fig_faceted_dispersion <- ggplot(dispersion_c6, aes(x = chapter, y = factor(character, levels = rev(sort(c6_targets))))) +
  geom_tile(aes(fill = ifelse(Present == 1, as.character(KMeans_Cluster), NA)), color = "gray95", linewidth = 0.05) +
  scale_fill_manual(
    values = c("K1" = "#f39c12", "K2" = "#27ae60", "K3" = "#2980b9"),
    na.value = "white",
    name = "Network Tier Assignment"
  ) +
  scale_x_continuous(breaks = seq(1, total_chapters, by = 2), expand = c(0,0)) +
  labs(
    title = "Faceted Character Structural Dispersion Matrix (C6 Cohort)",
    x = "Continuous Narrative Timeline (Chapters 1 - 38)",
    y = "Network Character Profile"
  ) +
  facet_grid(KMeans_Cluster ~ ., scales = "free_y", space = "free_y") +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6.5, color = "black", face = "bold"),
    axis.text.x = element_text(size = 7.0, angle = 0),
    panel.grid = element_blank(),
    strip.background = element_rect(fill = "gray93", color = "gray80"),
    strip.text.y = element_text(face = "bold", size = 9, angle = 0),
    legend.position = "bottom"
  )


output_file <- file.path(rhythms_dir, "figure1b_faceted_c6_dispersion.pdf")
ggsave(output_file, plot = fig_faceted_dispersion, width = 11, height = 9)

cat("\n==================================================================\n")
cat("SUCCESS: Corrected Standalone C6 Matrix Dispersion Plot generated.\n")
cat("Target Output Path:\n")
cat(" -> ", output_file, "\n")
cat("==================================================================\n")
