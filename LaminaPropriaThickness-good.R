
# ============================================================
# LAMINA PROPRIA THICKNESS ANALYSIS
# 15 SNAKES, 4 ANATOMICAL REGIONS, 3 TECHNICAL MEASUREMENTS
# ============================================================

# 1. LOAD PACKAGES

library(tidyverse)
library(lme4)
library(lmerTest)
library(emmeans)

# ============================================================
# 2. ENTER DATA
# ============================================================

lamina_data <- tribble(

  ~Snake_ID, ~Anatomical_Region, ~SVL, ~Lamina_Propria_Thickness,

  # BOCO019F

  "BOCO019F", "Left Lateral", 1415, 0.510038,
  "BOCO019F", "Left Lateral", 1415, 0.500395,
  "BOCO019F", "Left Lateral", 1415, 0.441672,
  "BOCO019F", "Right Lateral", 1415, 0.471497,
  "BOCO019F", "Right Lateral", 1415, 0.387522,
  "BOCO019F", "Right Lateral", 1415, 0.804264,
  "BOCO019F", "Cranial", 1415, 0.887898,
  "BOCO019F", "Cranial", 1415, 1.052083,
  "BOCO019F", "Cranial", 1415, 1.269304,
  "BOCO019F", "Caudal", 1415, 0.393309,
  "BOCO019F", "Caudal", 1415, 0.483782,
  "BOCO019F", "Caudal", 1415, 0.417759,

  # NF050F

  "NF050F", "Left Lateral", 592, 1.87258,
  "NF050F", "Left Lateral", 592, 1.87517,
  "NF050F", "Left Lateral", 592, 2.05951,
  "NF050F", "Right Lateral", 592, 1.88949,
  "NF050F", "Right Lateral", 592, 1.87143,
  "NF050F", "Right Lateral", 592, 1.87091,
  "NF050F", "Cranial", 592, 1.18211,
  "NF050F", "Cranial", 592, 1.33571,
  "NF050F", "Cranial", 592, 1.5692,
  "NF050F", "Caudal", 592, 2.780450,
  "NF050F", "Caudal", 592, 2.765361,
  "NF050F", "Caudal", 592, 2.776701,

  # PIRU002F

  "PIRU002F", "Left Lateral", 1404, 0.983413,
  "PIRU002F", "Left Lateral", 1404, 0.968931,
  "PIRU002F", "Left Lateral", 1404, 0.997088,
  "PIRU002F", "Right Lateral", 1404, 1.146311,
  "PIRU002F", "Right Lateral", 1404, 1.100284,
  "PIRU002F", "Right Lateral", 1404, 1.181821,
  "PIRU002F", "Cranial", 1404, 2.006696,
  "PIRU002F", "Cranial", 1404, 1.63608,
  "PIRU002F", "Cranial", 1404, 1.933082,
  "PIRU002F", "Caudal", 1404, 1.513561,
  "PIRU002F", "Caudal", 1404, 1.680319,
  "PIRU002F", "Caudal", 1404, 1.414214,

  # PIME001F

  "PIME001F", "Left Lateral", 144.1, 3.63954,
  "PIME001F", "Left Lateral", 144.1, 3.62423,
  "PIME001F", "Left Lateral", 144.1, 3.642506,
  "PIME001F", "Right Lateral", 144.1, 3.052393,
  "PIME001F", "Right Lateral", 144.1, 3.108391,
  "PIME001F", "Right Lateral", 144.1, 2.990311,
  "PIME001F", "Cranial", 144.1, 2.135567,
  "PIME001F", "Cranial", 144.1, 2.089501,
  "PIME001F", "Cranial", 144.1, 2.134741,
  "PIME001F", "Caudal", 144.1, 1.8862,
  "PIME001F", "Caudal", 144.1, 1.658904,
  "PIME001F", "Caudal", 144.1, 1.886447 
  
  # DITY002F

  "DITY002F", "Left Lateral", 903, 2.859469,
  "DITY002F", "Left Lateral", 903, 2.841758,
  "DITY002F", "Left Lateral", 903, 2.853969,
  "DITY002F", "Right Lateral", 903, 2.258798,
  "DITY002F", "Right Lateral", 903, 2.163178,
  "DITY002F", "Right Lateral", 903, 2.314121,
  "DITY002F", "Cranial", 903, 2.056381,
  "DITY002F", "Cranial", 903, 2.051,
  "DITY002F", "Cranial", 903, 2.053791,
  "DITY002F", "Caudal", 903, 2.086897,
  "DITY002F", "Caudal", 903, 2.087149,
  "DITY002F", "Caudal", 903, 2.080015,

  # AHNA003F

  "AHNA003F", "Left Lateral", 796, 0.946264,
  "AHNA003F", "Left Lateral", 796, 0.958517,
  "AHNA003F", "Left Lateral", 796, 0.945916,
  "AHNA003F", "Right Lateral", 796, 0.499014,
  "AHNA003F", "Right Lateral", 796, 0.538858,
  "AHNA003F", "Right Lateral", 796, 0.488625,
  "AHNA003F", "Cranial", 796, 0.746334,
  "AHNA003F", "Cranial", 796, 0.885417,
  "AHNA003F", "Cranial", 796, 0.735086,
  "AHNA003F", "Caudal", 796, 0.929739,
  "AHNA003F", "Caudal", 796, 0.922425,
  "AHNA003F", "Caudal", 796, 0.865075,

  # PAOB003F

  "PAOB003F", "Left Lateral", 990, 2.086485,
  "PAOB003F", "Left Lateral", 990, 2.642745,
  "PAOB003F", "Left Lateral", 990, 2.171054,
  "PAOB003F", "Right Lateral", 990, 2.131835,
  "PAOB003F", "Right Lateral", 990, 1.97627,
  "PAOB003F", "Right Lateral", 990, 2.042968,
  "PAOB003F", "Cranial", 990, 1.021736,
  "PAOB003F", "Cranial", 990, 1.128415,
  "PAOB003F", "Cranial", 990, 1.124878,
  "PAOB003F", "Caudal", 990, 1.323023,
  "PAOB003F", "Caudal", 990, 1.233548,
  "PAOB003F", "Caudal", 990, 1.314872,

  # LATR001F

  "LATR001F", "Left Lateral", 802, 1.510924,
  "LATR001F", "Left Lateral", 802, 1.521199,
  "LATR001F", "Left Lateral", 802, 1.525205,
  "LATR001F", "Right Lateral", 802, 1.586231,
  "LATR001F", "Right Lateral", 802, 1.595786,
  "LATR001F", "Right Lateral", 802,1.588567,
  "LATR001F", "Cranial", 802, 1.376615,
  "LATR001F", "Cranial", 802, 1.325419,
  "LATR001F", "Cranial", 802, 1.359585,
  "LATR001F", "Caudal", 802, 1.318684,
  "LATR001F", "Caudal", 802, 1.284675,
  "LATR001F", "Caudal", 802, 1.300027,

  # BUCA001F

  "BUCA001F", "Left Lateral", 957, 0.822961,
  "BUCA001F", "Left Lateral", 957, 0.666292,
  "BUCA001F", "Left Lateral", 957, 0.69215,
  "BUCA001F", "Right Lateral", 957, 1.079482,
  "BUCA001F", "Right Lateral", 957, 1.087526,
  "BUCA001F", "Right Lateral", 957, 1.080688,
  "BUCA001F", "Cranial", 957, 1.793402,
  "BUCA001F", "Cranial", 957, 1.678925,
  "BUCA001F", "Cranial", 957, 1.770029,
  "BUCA001F", "Caudal", 957, 1.526843,
  "BUCA001F", "Caudal", 957, 1.530286,
  "BUCA001F", "Caudal", 957, 1.582568,

  # PSCO001F

  "PSCO001F", "Left Lateral", 1322, 1.844809,
  "PSCO001F", "Left Lateral", 1322, 1.877212,
  "PSCO001F", "Left Lateral", 1322, 1.855103,
  "PSCO001F", "Right Lateral", 1322, 2.565547,
  "PSCO001F", "Right Lateral", 1322, 2.591588,
  "PSCO001F", "Right Lateral", 1322, 2.572572,
  "PSCO001F", "Cranial", 1322, 2.037586,
  "PSCO001F", "Cranial", 1322, 2.038535,
  "PSCO001F", "Cranial", 1322, 2.065108,
  "PSCO001F", "Caudal", 1322, 5.142975,
  "PSCO001F", "Caudal", 1322, 5.300943,
  "PSCO001F", "Caudal", 1322, 5.178548,

  # DEJA001F

  "DEJA001F", "Left Lateral", 1665, 2.660724,
  "DEJA001F", "Left Lateral", 1665, 2.687137,
  "DEJA001F", "Left Lateral", 1665, 2.784457,
  "DEJA001F", "Right Lateral", 1665, 2.417949,
  "DEJA001F", "Right Lateral", 1665, 2.484172,
  "DEJA001F", "Right Lateral", 1665, 2.297587,
  "DEJA001F", "Cranial", 1665, 2.98260,
  "DEJA001F", "Cranial", 1665, 2.999355,
  "DEJA001F", "Cranial", 1665, 2.990799,
  "DEJA001F", "Caudal", 1665, 2.794794,
  "DEJA001F", "Caudal", 1665, 2.684868,
  "DEJA001F", "Caudal", 1665, 2.844341,

  # LAFU006F

  "LAFU006F", "Left Lateral", 952, 2.956693,
  "LAFU006F", "Left Lateral", 952, 2.405203,
  "LAFU006F", "Left Lateral", 952, 2.546021,
  "LAFU006F", "Right Lateral", 952, 1.378317,
  "LAFU006F", "Right Lateral", 952, 1.423382,
  "LAFU006F", "Right Lateral", 952, 1.358538,
  "LAFU006F", "Cranial", 952, 2.073778,
  "LAFU006F", "Cranial", 952, 2.413971,
  "LAFU006F", "Cranial", 952, 2.533803,
  "LAFU006F", "Caudal", 952, 1.141151,
  "LAFU006F", "Caudal", 952, 1.352573,
  "LAFU006F", "Caudal", 952, 1.454334,

  # MECR001F

  "MECR001F", "Left Lateral", 1133, 1.532654,
  "MECR001F", "Left Lateral", 1133, 1.445131,
  "MECR001F", "Left Lateral", 1133, 1.5735,
  "MECR001F", "Right Lateral", 1133, 1.783606,
  "MECR001F", "Right Lateral", 1133, 2.076673,
  "MECR001F", "Right Lateral", 1133, 1.709065,
  "MECR001F", "Cranial", 1133, 0.857367,
  "MECR001F", "Cranial", 1133, 0.821132,
  "MECR001F", "Cranial", 1133, 0.77563,
  "MECR001F", "Caudal", 1133, 1.288607,
  "MECR001F", "Caudal", 1133, 1.284827,
  "MECR001F", "Caudal", 1133, 0.92635,

  # BOAL001F

  "BOAL001F", "Left Lateral", 1164, 0.643949,
  "BOAL001F", "Left Lateral", 1164, 0.674704,
  "BOAL001F", "Left Lateral", 1164, 0.941438,
  "BOAL001F", "Right Lateral", 1164, 1.53037,
  "BOAL001F", "Right Lateral", 1164, 1.644066,
  "BOAL001F", "Right Lateral", 1164, 1.555813,
  "BOAL001F", "Cranial", 1164, 1.033207,
  "BOAL001F", "Cranial", 1164, 1.043486,
  "BOAL001F", "Cranial", 1164, 0.99763,
  "BOAL001F", "Caudal", 1164, 0.656075,
  "BOAL001F", "Caudal", 1164, 0.650214,
  "BOAL001F", "Caudal", 1164, 0.651614,

  # CRHO002F

  "CRHO002F", "Left Lateral", 733, 0.647565,
  "CRHO002F", "Left Lateral", 733, 0.648784,
  "CRHO002F", "Left Lateral", 733, 0.749641,
  "CRHO002F", "Right Lateral", 733, 0.534487,
  "CRHO002F", "Right Lateral", 733, 0.534447,
  "CRHO002F", "Right Lateral", 733, 0.58035,
  "CRHO002F", "Cranial", 733, 0.713492,
  "CRHO002F", "Cranial", 733, 0.730775,
  "CRHO002F", "Cranial", 733, 0.415336,
  "CRHO002F", "Caudal", 733, 0.925443,
  "CRHO002F", "Caudal", 733, 1.05011,
  "CRHO002F", "Caudal", 733, 0.926257,



)

# ============================================================
# SET FACTOR ORDER
# ============================================================

region_order <- c(
  "Left Lateral",
  "Right Lateral",
  "Cranial",
  "Caudal"
)

snake_order <- unique(lamina_data$Snake_ID)

lamina_data <- lamina_data %>%
  mutate(
    Snake_ID = factor(Snake_ID, levels = snake_order),
    Anatomical_Region = factor(
      Anatomical_Region,
      levels = region_order
    )
  )

# ============================================================
# 3. CALCULATE MEAN, SD, AND SE FOR EACH SNAKE AND REGION
# ============================================================

snake_summary <- lamina_data %>%
  group_by(Snake_ID, Anatomical_Region) %>%
  summarise(
    SVL = first(SVL),
    Mean = mean(Lamina_Propria_Thickness, na.rm = TRUE),
    SD = sd(Lamina_Propria_Thickness, na.rm = TRUE),
    SE = SD / sqrt(sum(!is.na(Lamina_Propria_Thickness))),
    N = sum(!is.na(Lamina_Propria_Thickness)),
    .groups = "drop"
  )

print(snake_summary)

# ============================================================
# 4. LINEAR MIXED-EFFECTS MODEL
# ============================================================

# Three technical measurements are averaged within each
# snake and anatomical region. The snake is the biological unit.

model <- lmer(
  Mean ~ SVL + Anatomical_Region + (1 | Snake_ID),
  data = snake_summary
)

summary(model)

anova(model)

# ============================================================
# 5. CALCULATE SVL-ADJUSTED MEANS
# ============================================================

mean_SVL <- mean(snake_summary$SVL)

SVL_slope <- fixef(model)["SVL"]

snake_summary$Adjusted_Mean <-
  snake_summary$Mean -
  SVL_slope * (snake_summary$SVL - mean_SVL)

# ============================================================
# 6. ONE CONTINUOUS BAR GRAPH: ALL 15 SNAKES
# ============================================================

# Each snake appears once on the x-axis.
# Four side-by-side bars represent anatomical regions.
# Error bars represent +/- 1 SD of the 3 technical measurements.

bar_dodge <- position_dodge(width = 0.85)

snake_bar_graph <- ggplot(
  snake_summary,
  aes(
    x = Snake_ID,
    y = Mean,
    fill = Anatomical_Region,
    group = Anatomical_Region
  )
) +

  geom_col(
    position = bar_dodge,
    width = 0.78,
    color = "black",
    linewidth = 0.25
  ) +

  geom_errorbar(
    aes(
      ymin = Mean - SD,
      ymax = Mean + SD
    ),
    position = bar_dodge,
    width = 0.16,
    linewidth = 0.4,
    color = "black"
  ) +

  scale_x_discrete(
    limits = snake_order,
    drop = FALSE
  ) +

  scale_fill_manual(
    values = c(
      "Left Lateral" = "#4472C4",
      "Right Lateral" = "#70AD47",
      "Cranial" = "#ED7D31",
      "Caudal" = "#A5A5A5"
    ),
    breaks = region_order,
    drop = FALSE
  ) +

  labs(
    x = "Individual Snake",
    y = "Mean Lamina Propria Thickness (mm)",
    fill = "Anatomical Region"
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
      size = 10
    ),
    axis.text.x = element_text(
      angle = 55,
      hjust = 1,
      vjust = 1,
      size = 9
    ),
    axis.text.y = element_text(size = 9),
    axis.title = element_text(size = 11),
    legend.position = "bottom",
    legend.title = element_text(face = "bold")
  )

print(snake_bar_graph)

# Save graph

ggsave(
  filename = "All_15_Snakes_Lamina_Propria_Thickness_Bar_Graph.png",
  plot = snake_bar_graph,
  width = 22,
  height = 9,
  dpi = 300,
  limitsize = FALSE
)

# ============================================================
# 7. MODEL-ESTIMATED ANATOMICAL REGION MEANS
# WITH 95% CONFIDENCE INTERVALS
# ============================================================

region_means <- emmeans(
  model,
  ~ Anatomical_Region,
  at = list(SVL = mean_SVL)
)

region_CI <- as.data.frame(
  confint(region_means, level = 0.95)
)

print(region_CI)

# ============================================================
# 8. TUKEY-ADJUSTED PAIRWISE COMPARISONS
# ============================================================

region_comparisons <- pairs(
  region_means,
  adjust = "tukey"
)

print(region_comparisons)

print(confint(region_comparisons))
# ============================================================
# 9. INDIVIDUAL SNAKE COMPARISON
# LAMINA PROPRIA THICKNESS
# ============================================================

# Compare lamina propria thickness between individual snakes,
# accounting for SVL and anatomical region.

snake_model <- lm(
  Mean ~ SVL + Anatomical_Region + Snake_ID,
  data = snake_summary
)

# ============================================================
# 10. OVERALL ANOVA: DIFFERENCES BETWEEN SNAKES
# ============================================================

snake_anova <- drop1(
  snake_model,
  test = "F"
)

print(snake_anova)

# Extract overall p-value for Snake_ID

snake_overall_p <- snake_anova["Snake_ID", "Pr(>F)"]

cat(
  "\nOVERALL LAMINA PROPRIA THICKNESS DIFFERENCE BETWEEN SNAKES\n"
)

cat(
  "F-test p-value:",
  format.pval(snake_overall_p, digits = 5),
  "\n"
)

# ============================================================
# 11. ADJUSTED MEAN LAMINA PROPRIA THICKNESS FOR EACH SNAKE
# ============================================================

lamina_propria_snake_means <- emmeans(
  snake_model,
  ~ Snake_ID,
  at = list(SVL = mean_SVL)
)

print(lamina_propria_snake_means)

# 95% CONFIDENCE INTERVALS

lamina_propria_snake_CI <- confint(
  lamina_propria_snake_means
)

print(lamina_propria_snake_CI)

# ============================================================
# 12. TUKEY PAIRWISE COMPARISONS BETWEEN SNAKES
# ============================================================

lamina_propria_snake_comparisons <- pairs(
  lamina_propria_snake_means,
  adjust = "tukey"
)

# Convert results into a data frame

lamina_propria_snake_results <- as.data.frame(
  summary(lamina_propria_snake_comparisons)
)

# Display all pairwise comparisons and p-values

cat("\nALL PAIRWISE LAMINA PROPRIA THICKNESS COMPARISONS:\n")

print(
  lamina_propria_snake_results,
  row.names = FALSE
)

# ============================================================
# 13. IDENTIFY SIGNIFICANT DIFFERENCES BETWEEN SNAKES
# ============================================================

significant_lamina_propria_snakes <- lamina_propria_snake_results %>%
  filter(p.value < 0.05)

cat("\nSIGNIFICANT LAMINA PROPRIA THICKNESS DIFFERENCES (p < 0.05):\n")

if (nrow(significant_lamina_propria_snakes) > 0) {

  print(significant_lamina_propria_snakes)

} else {

  cat(
    "No statistically significant pairwise differences ",
    "between individual snakes were detected.\n"
  )

}

# ============================================================
# 14. EXPORT LAMINA PROPRIA THICKNESS RESULTS
# ============================================================

write.csv(
  as.data.frame(lamina_propria_snake_means),
  "Lamina_Propria_Thickness_Individual_Snake_Means.csv",
  row.names = FALSE
)

write.csv(
  lamina_propria_snake_results,
  "Lamina_Propria_Thickness_Individual_Snake_Pairwise.csv",
  row.names = FALSE
)

write.csv(
  significant_lamina_propria_snakes,
  "Lamina_Propria_Thickness_Significant_Snake_Differences.csv",
  row.names = FALSE
)

# ============================================================
# 15. COMPLETION MESSAGE
# ============================================================

cat(
  "\nLAMINA PROPRIA THICKNESS ANALYSIS COMPLETE!\n",
  "Individual snake comparisons completed.\n",
  "Overall ANOVA p-value calculated.\n",
  "Tukey pairwise p-values exported.\n"
)
# ============================================================
# 16. SAVE SUMMARY TABLES
# ============================================================

write.csv(
  snake_summary,
  "Individual_Snake_Lamina_Propria_Thickness_SD_SE.csv",
  row.names = FALSE
)

write.csv(
  region_CI,
  "SVL_Adjusted_Lamina_Propria_Region_Marginal_Means_95CI.csv",
  row.names = FALSE
)

write.csv(
  as.data.frame(region_comparisons),
  "Lamina_Propria_Region_Pairwise_Comparisons.csv",
  row.names = FALSE
)

cat(
  "Lamina propria thickness analysis complete. ",
  "The bar graph and summary tables have been saved.\n"
)
