
# ==========================================
# 1. LOAD PACKAGES
# ==========================================

library(ggplot2)
library(lme4)
library(lmerTest)
library(dplyr)


# ==========================================
# 2. CREATE DATASET
# ==========================================

snake_data <- data.frame(

  Snake_ID = rep(c(
    "BOCO019F", "NF050F", "PIRU002F",
    "DITY002F", "AHNA003F", "PAOB003F",
    "LATR001F", "BUCA001F", "PSCO001F",
    "DEJA001F", "LAFU006F", "MECR001F",
    "BOAL001F", "CRHO002F", "PIME001F"
  ), each = 4),

  Anatomical_Region = rep(c(
    "Caudal", "Cranial",
    "Left Lateral", "Right Lateral"
  ), times = 15),

  SVL = rep(c(
    1415, 592, 1404, 903, 796,
    990, 802, 957, 1322, 1665,
    952, 1133, 1164, 733, 144.1
  ), each = 4),

  Tissue_Density = c(
    27.05, 53.98, 26.29, 52.84,
    95.83, 91.59, 92.53, 89.95,
    97.93, 91.61, 96.69, 94.26,
    79.86, 87.62, 74.28, 78.10,
    97.33, 99.56, 98.27, 99.47,
    99.35, 98.57, 71.85, 75.98,
    99.80, 96.12, 97.03, 98.12,
    97.91, 98.40, 97.06, 97.83,
    94.87, 93.51, 91.62, 95.08,
    99.23, 98.61, 99.15, 95.46,
    86.89, 72.86, 96.21, 87.86,
    99.37, 86.30, 93.59, 77.48,
    97.69, 82.60, 95.61, 97.57,
    91.29, 99.67, 98.55, 89.89,
    85.92, 85.59, 86.18, 86.08
  )
)


# ==========================================
# 3. SET FACTOR ORDER
# ==========================================

snake_data$Snake_ID <- factor(
  snake_data$Snake_ID,
  levels = c(
    "BOCO019F", "NF050F", "PIRU002F",
    "DITY002F", "AHNA003F", "PAOB003F",
    "LATR001F", "BUCA001F", "PSCO001F",
    "DEJA001F", "LAFU006F", "MECR001F",
    "BOAL001F", "CRHO002F", "PIME001F"
  )
)

snake_data$Anatomical_Region <- factor(
  snake_data$Anatomical_Region,
  levels = c(
    "Caudal", "Cranial",
    "Left Lateral", "Right Lateral"
  )
)


# ==========================================
# 4. MIXED-EFFECTS MODEL
# ==========================================

density_model <- lmer(
  Tissue_Density ~ SVL + Anatomical_Region +
    (1 | Snake_ID),
  data = snake_data,
  REML = TRUE
)

summary(density_model)
anova(density_model)


# ==========================================
# 5. ADJUST DENSITY FOR SVL
# ==========================================

mean_SVL <- mean(snake_data$SVL)

SVL_slope <- fixef(density_model)["SVL"]

snake_data$Adjusted_Density <-
  snake_data$Tissue_Density -
  SVL_slope * (snake_data$SVL - mean_SVL)


# ==========================================
# 6. CALCULATE MEAN ADJUSTED DENSITY
#    FOR EACH SNAKE
# ==========================================

snake_means <- snake_data %>%
  group_by(Snake_ID) %>%
  summarise(
    Mean_Adjusted_Density = mean(Adjusted_Density),
    .groups = "drop"
  )


# ==========================================
# 7. TUKEY'S OUTLIER DETECTION
# ==========================================

Q1 <- quantile(
  snake_means$Mean_Adjusted_Density,
  0.25
)

Q3 <- quantile(
  snake_means$Mean_Adjusted_Density,
  0.75
)

IQR_value <- IQR(
  snake_means$Mean_Adjusted_Density
)

Lower_Bound <- Q1 - 1.5 * IQR_value
Upper_Bound <- Q3 + 1.5 * IQR_value


# Identify outlier snakes

snake_means <- snake_means %>%
  mutate(
    Outlier = Mean_Adjusted_Density < Lower_Bound |
              Mean_Adjusted_Density > Upper_Bound
  )

# Display outlier results

print(snake_means)

cat("\nTukey Lower Bound:", Lower_Bound, "\n")
cat("Tukey Upper Bound:", Upper_Bound, "\n")

cat("\nIdentified Outlier Snake(s):\n")

print(
  snake_means %>%
    filter(Outlier)
)


# ==========================================
# 8. ADD OUTLIER INFORMATION TO DATASET
# ==========================================

snake_data <- snake_data %>%
  left_join(
    snake_means %>% select(Snake_ID, Outlier),
    by = "Snake_ID"
  )

snake_data$Outlier_Label <- ifelse(
  snake_data$Outlier,
  as.character(snake_data$Snake_ID),
  NA
)


# ==========================================
# 9. CREATE RAINCLOUD PLOT
# ==========================================

raincloud_plot <- ggplot(
  snake_data,
  aes(
    x = Anatomical_Region,
    y = Adjusted_Density,
    fill = Anatomical_Region
  )
) +

  # Distribution
  geom_violin(
    trim = FALSE,
    alpha = 0.45,
    color = "black",
    width = 0.85
  ) +

  # Individual measurements
  geom_jitter(
    aes(color = Anatomical_Region),
    width = 0.08,
    height = 0,
    size = 2.5,
    alpha = 0.8
  ) +

  # Boxplot
  geom_boxplot(
    width = 0.13,
    fill = "white",
    color = "black",
    outlier.shape = NA,
    alpha = 0.9
  ) +

  # Colours
  scale_fill_manual(
    values = c(
      "Caudal" = "#A5A5A5",
      "Cranial" = "#ED7D31",
      "Left Lateral" = "#4472C4",
      "Right Lateral" = "#70AD47"
    )
  ) +

  scale_color_manual(
    values = c(
      "Caudal" = "#737373",
      "Cranial" = "#C55A11",
      "Left Lateral" = "#2F5597",
      "Right Lateral" = "#548235"
    )
  ) +

  labs(
    title = "SVL-Adjusted Tissue Density",
    subtitle = "Red points indicate measurements from Tukey outlier snakes",
    x = "Anatomical Region",
    y = "Adjusted Lamina Propria Density (%)"
  ) +

  theme_classic() +

  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    ),

    plot.subtitle = element_text(
      hjust = 0.5,
      size = 11
    ),

    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    legend.position = "none"
  )


# ==========================================
# 10. DISPLAY FINAL PLOT
# ==========================================

print(raincloud_plot)


# ==========================================
# 11. SAVE HIGH-RESOLUTION GRAPH
# ==========================================

ggsave(
  filename = "SVL_Adjusted_Tissue_Density_Tukey_Outliers.png",
  plot = raincloud_plot,
  width = 10,
  height = 7,
  dpi = 300
)


# ==========================================
# 12. SAVE OUTLIER RESULTS
# ==========================================

write.csv(
  snake_means,
  "Tukey_Snake_Outlier_Results.csv",
  row.names = FALSE
)
