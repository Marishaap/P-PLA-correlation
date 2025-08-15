df_marisha <- marisha %>%
  mutate(
    TABLE  = str_extract(name, "T\\d+") %>% str_remove("T"),
    COL    = str_extract(name, "T\\d+([A-Z])") %>% str_remove("T\\d+"),
    ROW    = str_extract(name, "[A-Z](\\d+)R") %>% str_remove("R") %>% str_remove("[A-Z]"),
    Round  = str_extract(name, "R\\d+") %>% str_remove("R"),
    LK_ID  = str_extract(name, "LK\\d+") %>% str_remove("LK")
  )

df_marisha <- df_marisha %>%
  filter(Round == 1)

setwd("C:/Users/Gebruiker/Downloads/Thesis data")

Data_round1 <- read.table(
  file="Cleaned_data_round1.csv",
  header = TRUE,
  sep = ","
)

Data_round1 <- Data_round1 %>%
  filter(Round.Order == 95)

Data_round1 <- Data_round1 %>%
  mutate(
    TREATMENT = case_when(
      TABLE %in% c(1, 2) ~ "Low P",
      TABLE == 3 ~ "Control",
      TRUE ~ NA_character_  # voor veiligheid als er iets onverwachts in TABLE staat
    )
  )


Data_round1 <- Data_round1 %>%
  select(TABLE, ROW, COL, Size, FvFm, NPQ, LK_ID, TREATMENT)

Data_round1 <- Data_round1 %>%
  mutate(TABLE = as.character(TABLE))
Data_round1 <- Data_round1 %>%
  mutate(ROW = as.character(ROW))


Size_P <- left_join(df_marisha, Data_round1, 
                       by = c("TABLE", "COL", "ROW", "LK_ID"))

#gemiddeldes computeren hier 

Size_P <- Size_P %>%
  group_by(name) %>%
  summarise(across(everything(), ~ if(is.numeric(.)) mean(., na.rm = TRUE) else first(.))) %>%
  ungroup()


Size_P <- Size_P %>% filter(!is.na(TREATMENT))


ggplot(Size_P, aes(x = P, y = Size, color = TREATMENT)) +
  geom_point(size = 3, alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE, aes(group = TREATMENT)) +
  labs(title = "Pi concentration vs. PLA",
       x = "Pi concentration", y = "PLA") +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )



Size_P$TREATMENT <- as.factor(Size_P$TREATMENT)

# Run ANOVA
anova_result <- aov(Size ~ TREATMENT, data = Size_P)
summary(anova_result)


library(dplyr)

# Controleer of de kolom TREATMENT correct gespeld is en karakter is
Size_P$TREATMENT <- as.character(Size_P$TREATMENT)

# Subset voor alleen Control
SizeP_control <- Size_P %>% filter(TREATMENT == "Control")

ggplot(SizeP_control, aes(x = Size, y = P, color = TREATMENT)) +
  geom_point(size = 3, alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE, aes(group = TREATMENT)) +
  labs(title = "Fosfor vs. PLA per Treatment",
       x = "Phosphorus (P)", y = "PLA") +
  theme_minimal()

model_P_control <- lm(Size ~ P, data = SizeP_control)
summary(model_P_control)

library(ggplot2)
library(ggpmisc)


plot1 <- ggplot(SizeP_control, aes(x = P, y = Size)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE, color = "#1B9E77") +
  stat_poly_eq(
    aes(label = paste(..eq.label.., ..rr.label.., ..p.value.label.., sep = "   ")),
    formula = y ~ x,
    parse = FALSE,
    output.type = "text",
    label.x = "right",
    label.y = 0.1,
    size = 5  # grootte van het label met p-waarde en R²
  ) +
  labs(
    title = "P concentration vs. PLA (Control)",
    x = "P concentration",
    y = "Projected Leaf Area"
  ) +
  coord_cartesian(xlim = c(200, 13000), ylim = c(0, 110000)) +
  theme_minimal(base_size = 14) +  # algemene basistekstgrootte
  theme(
    plot.title = element_text(size = 16),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 12)
  )

# Subset voor alleen Low P
SizeP_LowP <- Size_P %>% filter(TREATMENT == "Low P")

ggplot(SizeP_LowP, aes(x = P, y = Size, color = TREATMENT)) +
  geom_point(size = 3, alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE, aes(group = TREATMENT)) +
  labs(title = "Fosfor vs. PLA per Treatment",
       x = "Phosphorus (P)", y = "PLA") +
  theme_minimal()

model_P_LowP <- lm(Size ~ P, data = SizeP_LowP)
summary(model_P_LowP)

library(ggplot2)
library(ggpmisc)


plot2 <- ggplot(SizeP_LowP, aes(x = P, y = Size)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE, color = "#D95F02") +
  stat_poly_eq(
    aes(label = paste(..eq.label.., ..rr.label.., ..p.value.label.., sep = "   ")),
    formula = y ~ x,
    parse = FALSE,           # << belangrijk!
    output.type = "text",    # << belangrijk!
    label.x = "right",
    label.y = 0.1,
    size = 5
  ) +
  labs(
    title = "P concentration vs. PLA (Low P)",
    x = "P concentration",
    y = "Projected Leaf Area"
  ) +
  coord_cartesian(xlim = c(200, 13000), ylim = c(0, 110000)) +
  theme_minimal(base_size = 14) +  # algemene basistekstgrootte
  theme(
    plot.title = element_text(size = 16),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 12)
  )

library(patchwork)

plot1 + plot2

