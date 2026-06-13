# Generates report figures/tables into output/.
# Run from the project root: Rscript scripts/Figures.R

library(dplyr)
library(ggplot2)
library(tidyr)
library(ggrepel)

data_dir   <- "data"
output_dir <- "output"

flood      <- read.csv(file.path(data_dir, "quezon_city_flood_cleaned.csv"),      stringsAsFactors = FALSE)
landslide  <- read.csv(file.path(data_dir, "quezon_city_landslide_cleaned.csv"),  stringsAsFactors = FALSE)
population <- read.csv(file.path(data_dir, "quezon_city_population_cleaned.csv"), stringsAsFactors = FALSE)
earthquake <- read.csv(file.path(data_dir, "earthquakes_phivolcs_clean.csv"),     stringsAsFactors = FALSE)
stormsurge <- read.csv(file.path(data_dir, "quezon_stormsurge_cleaned.csv"),      stringsAsFactors = FALSE)

rescale_0_100 <- function(x) {
  rng <- range(x, na.rm = TRUE)
  if (diff(rng) == 0) return(rep(50, length(x)))
  100 * (x - rng[1]) / diff(rng)
}

label_risk <- function(score) {
  ifelse(score >= 67, "High", ifelse(score >= 34, "Moderate", "Low"))
}

# Figure 4.1
# Same formula as the dashboard (data_prep.R) so report and app numbers agree
flood_summary <- flood %>%
  mutate(
    period_weight = case_when(
      return_period_years == 5   ~ 0.5,
      return_period_years == 25  ~ 0.75,
      return_period_years == 100 ~ 1.0,
      TRUE ~ 0.5
    ),
    flood_risk_score = round(rescale_0_100(flood_depth_class * period_weight), 1),
    risk_level = label_risk(flood_risk_score),
    label = paste0(flood_depth_description, "\n(", return_period_years, "-yr)")
  ) %>%
  arrange(desc(flood_risk_score))

fig1 <- ggplot(flood_summary,
               aes(x = reorder(label, flood_risk_score),
                   y = flood_risk_score,
                   fill = risk_level)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = round(flood_risk_score, 1)),
            hjust = -0.2, size = 3.5, color = "#333333") +
  scale_fill_manual(
    values = c("High" = "#e63946", "Moderate" = "#f4a261", "Low" = "#2dc653"),
    breaks = c("High", "Moderate", "Low")
  ) +
  coord_flip() +
  scale_y_continuous(limits = c(0, 115), expand = c(0, 0)) +
  labs(
    title    = "Figure 4.1 — Flood Risk Score by Flood Depth Class and Return Period",
    subtitle = "Quezon City — Project NOAH Flood Hazard Data",
    x        = "Flood Scenario",
    y        = "Flood Risk Score (0–100)",
    fill     = "Risk Level",
    caption  = "Source: quezon_city_flood_cleaned.csv"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title         = element_text(face = "bold", size = 13),
    plot.subtitle      = element_text(color = "#555555", size = 10),
    legend.position    = "right",
    panel.grid.major.y = element_blank()
  )

ggsave(file.path(output_dir, "figure_4_1.png"), plot = fig1, width = 9, height = 5, dpi = 150)

# Figure 4.2
pop_vuln <- population %>%
  filter(toupper(barangay) != "QUEZON CITY") %>%
  mutate(
    across(c(total_both_sexes,
             age_Under_1_mf, age_1_mf, age_2_mf, age_3_mf, age_4_mf, age_5_mf,
             age_60_mf, age_61_mf, age_62_mf, age_63_mf, age_64_mf,
             age_65_mf, age_66_mf, age_67_mf, age_68_mf, age_69_mf,
             age_70_mf, age_71_mf, age_72_mf, age_73_mf, age_74_mf,
             age_75_mf, age_76_mf, age_77_mf, age_78_mf, age_79_mf,
             age_80_and_Over_mf), as.numeric)
  ) %>%
  rowwise() %>%
  mutate(
    children       = sum(c_across(age_Under_1_mf:age_5_mf), na.rm = TRUE),
    seniors        = sum(c_across(age_60_mf:age_80_and_Over_mf), na.rm = TRUE),
    vulnerable_pop = children + seniors
  ) %>%
  ungroup() %>%
  mutate(
    pop_score  = rescale_0_100(total_both_sexes),
    vuln_score = rescale_0_100(vulnerable_pop),
    risk_level = label_risk(vuln_score)
  )

top_labels <- pop_vuln %>% slice_max(vuln_score, n = 20)

fig2 <- ggplot(pop_vuln, aes(x = pop_score, y = vuln_score)) +
  annotate("rect", xmin = 50, xmax = 100, ymin = 50, ymax = 100,
           fill = "#e63946", alpha = 0.06) +
  annotate("text", x = 75, y = 97,
           label = "High Priority\n(High Pop + High Vulnerability)",
           size = 2.8, color = "#e63946", fontface = "italic") +
  geom_point(aes(color = risk_level), size = 2.5, alpha = 0.75) +
  geom_text_repel(data = top_labels, aes(label = barangay),
                  size = 2.3, color = "#333333", max.overlaps = 20,
                  box.padding = 0.3) +
  geom_vline(xintercept = 50, linetype = "dashed", color = "#aaaaaa", linewidth = 0.4) +
  geom_hline(yintercept = 50, linetype = "dashed", color = "#aaaaaa", linewidth = 0.4) +
  scale_color_manual(
    values = c("High" = "#e63946", "Moderate" = "#f4a261", "Low" = "#2dc653"),
    breaks = c("High", "Moderate", "Low")
  ) +
  labs(
    title    = "Figure 4.2 — Population Size vs. Vulnerable Population Score by Barangay",
    subtitle = "Quezon City — PSA Census Data | Vulnerable = children 0–5 + seniors 60+",
    x        = "Population Size Score (0–100)",
    y        = "Vulnerable Population Score (0–100)",
    color    = "Vulnerability Level",
    caption  = "Source: quezon_city_population_cleaned.csv | Top 20 barangays labeled"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(color = "#555555", size = 10)
  )

ggsave(file.path(output_dir, "figure_4_2.png"), plot = fig2, width = 10, height = 7, dpi = 150)

# Figure 4.3
# NOTE: rescale_0_100 must run across ALL rows/groups before any grouped
# summarise — applied to a single group (or a scalar) it degenerates to 50.
flood_agg <- flood %>%
  mutate(
    period_weight = case_when(
      return_period_years == 5   ~ 0.5,
      return_period_years == 25  ~ 0.75,
      return_period_years == 100 ~ 1.0,
      TRUE ~ 0.5
    ),
    flood_risk_score = rescale_0_100(flood_depth_class * period_weight)
  ) %>%
  group_by(return_period_years) %>%
  summarise(avg_score = mean(flood_risk_score), .groups = "drop") %>%
  mutate(hazard_type = "Flood",
         group = paste0(return_period_years, "-yr Return Period"))

land_agg <- landslide %>%
  mutate(land_score = rescale_0_100(hazard_class)) %>%
  group_by(hazard_description) %>%
  summarise(avg_score = mean(land_score), .groups = "drop") %>%
  mutate(hazard_type = "Landslide") %>%
  rename(group = hazard_description)

eq_local <- earthquake %>%
  mutate(magnitude = as.numeric(magnitude)) %>%
  filter(!is.na(magnitude)) %>%
  mutate(mag_bin = cut(magnitude,
                       breaks = c(0, 2, 4, 8),
                       labels = c("Minor (<2)", "Light (2–4)", "Moderate–Strong (4+)"))) %>%
  group_by(mag_bin) %>%
  summarise(avg_mag = mean(magnitude), .groups = "drop") %>%
  mutate(avg_score   = rescale_0_100(avg_mag),
         hazard_type = "Earthquake") %>%
  select(-avg_mag) %>%
  rename(group = mag_bin)

surge_agg <- stormsurge %>%
  mutate(
    advisory_weight = as.numeric(substr(storm_surge_advisory, 4, 4)) * 0.25,
    surge_score     = rescale_0_100(hazard_class * advisory_weight)
  ) %>%
  group_by(storm_surge_advisory) %>%
  summarise(avg_score = mean(surge_score), .groups = "drop") %>%
  mutate(hazard_type = "Storm Surge") %>%
  rename(group = storm_surge_advisory)

multi_hazard <- bind_rows(flood_agg, land_agg, eq_local, surge_agg)

fig3 <- ggplot(multi_hazard, aes(x = group, y = avg_score, fill = hazard_type)) +
  geom_col(width = 0.6, position = "dodge") +
  geom_text(aes(label = round(avg_score, 1)),
            position = position_dodge(width = 0.6),
            vjust = -0.4, size = 3, color = "#333333") +
  scale_fill_manual(
    values = c("Flood" = "#48cae4", "Landslide" = "#f4a261",
               "Earthquake" = "#e63946", "Storm Surge" = "#9b59b6")
  ) +
  scale_y_continuous(limits = c(0, 115), expand = c(0, 0)) +
  facet_wrap(~ hazard_type, scales = "free_x") +
  labs(
    title    = "Figure 4.3 — Risk Score Comparison Across Four Hazard Types",
    subtitle = "Quezon City & Quezon Province — Flood, Landslide, Earthquake, and Storm Surge Hazard Data",
    x        = NULL,
    y        = "Average Risk Score (0–100)",
    fill     = "Hazard Type",
    caption  = "Sources: quezon_city_flood_cleaned.csv, quezon_city_landslide_cleaned.csv, earthquakes_phivolcs_clean.csv, quezon_stormsurge_cleaned.csv"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title      = element_text(face = "bold", size = 13),
    plot.subtitle   = element_text(color = "#555555", size = 10),
    axis.text.x     = element_text(angle = 25, hjust = 1, size = 9),
    strip.text      = element_text(face = "bold"),
    legend.position = "none"
  )

ggsave(file.path(output_dir, "figure_4_3.png"), plot = fig3, width = 11, height = 6, dpi = 150)

# Table 4.1
table_4_1 <- pop_vuln %>%
  count(risk_level) %>%
  mutate(
    Percentage   = paste0(round(100 * n / sum(n), 1), "%"),
    `Risk Level` = risk_level
  ) %>%
  select(`Risk Level`, Count = n, Percentage) %>%
  arrange(factor(`Risk Level`, levels = c("High", "Moderate", "Low")))

print(table_4_1)
write.csv(table_4_1, file.path(output_dir, "table_4_1.csv"), row.names = FALSE)
