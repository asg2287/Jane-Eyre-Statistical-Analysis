
library(tidyverse)
library(survival)


target_dir <- "/Users/ale/Desktop/Jane Eyre/JE JP\\/JD"
dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)


raw_data <- read_csv("/Users/ale/Downloads/JaneEyreTagging_January11.csv") %>%
  mutate(CHARACTER = str_to_title(str_trim(CHARACTER)))


all_chapters <- unique(raw_data$CHAPTER) %>% sort()
all_characters <- unique(raw_data$CHARACTER)

presence_timeline <- raw_data %>%
  group_by(CHAPTER, CHARACTER) %>%
  summarise(Present = as.integer(sum(N, na.rm = TRUE) > 0), .groups = "drop") %>%
  complete(CHAPTER = all_chapters, CHARACTER = all_characters, fill = list(Present = 0)) %>%
  arrange(CHARACTER, CHAPTER)


calc_markov_transitions <- function(df) {
  df %>%
    group_by(CHARACTER) %>%
    mutate(Next_State = lead(Present)) %>%
    filter(!is.na(Next_State)) %>%
    summarise(
      Total_Abs  = sum(Present == 0),
      P00        = if_else(Total_Abs == 0, 0, sum(Present == 0 & Next_State == 0) / Total_Abs),
      P01        = if_else(Total_Abs == 0, 0, sum(Present == 0 & Next_State == 1) / Total_Abs),
      Total_Pres = sum(Present == 1),
      P10        = if_else(Total_Pres == 0, 0, sum(Present == 1 & Next_State == 0) / Total_Pres),
      P11        = if_else(Total_Pres == 0, 0, sum(Present == 1 & Next_State == 1) / Total_Pres),
      .groups = "drop"
    )
}

markov_matrix <- calc_markov_transitions(presence_timeline)

absence_spells <- presence_timeline %>%
  group_by(CHARACTER) %>%
  mutate(spell_id = with(rle(Present), rep(seq_along(lengths), lengths))) %>%
  filter(Present == 0) %>%
  group_by(CHARACTER, spell_id) %>%
  summarise(Absence_Duration = n(), .groups = "drop_last") %>%
  summarise(
    Median_Absence = median(Absence_Duration, na.rm = TRUE),
    .groups = "drop"
  )


rhythm_table_final <- markov_matrix %>%
  left_join(absence_spells, by = "CHARACTER") %>%
  mutate(Median_Absence = replace_na(Median_Absence, 0)) %>%
  select(CHARACTER, P00, P01, P10, P11, Median_Absence) %>%
  arrange(desc(P01))

print(rhythm_table_final)


write_csv(rhythm_table_final, file.path(target_dir, "JANE_EYRE_MARKOV_SURVIVAL_METRICS.csv"))


top_15_characters <- raw_data %>%
  group_by(CHARACTER) %>%
  summarise(Total_N = sum(N, na.rm = TRUE)) %>%
  arrange(desc(Total_N)) %>% head(15) %>% pull(CHARACTER)

p_disp1 <- presence_timeline %>%
  filter(CHARACTER %in% top_15_characters) %>%
  ggplot(aes(x = CHAPTER, y = CHARACTER, fill = factor(Present))) +
  geom_tile(color = "white", linewidth = 0.2) +
  scale_fill_manual(values = c("#f0f0f0", "#313695"), labels = c("Absent", "Present"), name = "State") +
  theme_minimal() +
  labs(title = "Jane Eyre Key Cohort Dispersion Matrix", x = "Chronological Chapter", y = "")

ggsave(file.path(target_dir, "JANE_EYRE_COHORT_DISPERSION.png"), plot = p_disp1, width = 10, height = 6, dpi = 300)


km_data <- presence_timeline %>%
  group_by(CHARACTER) %>%
  mutate(spell_id = cumsum(Present != lag(Present, default = first(Present)))) %>%
  filter(Present == 0) %>%
  group_by(CHARACTER, spell_id) %>%
  summarise(Duration = n(), Status = 1, .groups = "drop")

km_fit <- survfit(Surv(Duration, Status) ~ 1, data = km_data)

png(file.path(target_dir, "JANE_EYRE_SURVIVAL_BY_CHARACTER.png"), width = 1800, height = 1400, res = 300)
plot(km_fit, col = "#313695", lwd = 2,
     xlab = "Absence Duration (Chapters)", ylab = "Probability of Remaining Absent",
     main = "Aggregate Narrative Reintroduction Survival Function")
dev.off()
