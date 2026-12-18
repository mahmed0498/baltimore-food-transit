library(sf)
library(ggplot2)
library(dplyr)
library(readr)
library(patchwork)
library(scales)
library(tidyr)

dir.create("visualization_output", showWarnings = FALSE)

# Color Palettes (5-shade gradients)
primary_gradient     <- c("#5D91C0", "#316697", "#11497C", "#05325B", "#011120")
secondary_gradient_1 <- c("#8F60C5", "#65349D", "#461282", "#30065F", "#100122")
secondary_gradient_2 <- c("#A1EB68", "#79CE38", "#50AA0B", "#367D00", "#132C00")

primary_color        <- "#11497C" #LRT
secondary_color_1    <- "#461282" # BRT
secondary_color_2    <- "#50AA0B" # Baseline

# Load Data
data_path <-  "output/baltimore_tracts_r5r_food_access.geojson"
gdf <- st_read(data_path, quiet = TRUE) %>% mutate(GEOID = as.character(GEOID)) %>% st_transform(2248)
df <- st_drop_geometry(gdf)


# ------------------------------------------------------------------------------
# 3. Demographic Equity Impact Split into Quartiles (Q1 - Q4) in Catchment Area
# ------------------------------------------------------------------------------
df_corr <- filter(df, is_redline_corridor)
if (nrow(df_corr) == 0) df_corr <- df

df_corr_q <- df_corr %>%
  mutate(
    # Quartile splits using ntile(x, 4)
    snap_q = ntile(pct_snap_households, 4),
    snap_tier = case_when(
      snap_q == 1 ~ "Q1 (Lowest)",
      snap_q == 2 ~ "Q2 (Low-Mid)",
      snap_q == 3 ~ "Q3 (Mid-High)",
      snap_q == 4 ~ "Q4 (Highest)"
    ) %>% factor(levels = c("Q1 (Lowest)", "Q2 (Low-Mid)", "Q3 (Mid-High)", "Q4 (Highest)")),
    
    poverty_q = ntile(pct_below_poverty, 4),
    poverty_tier = case_when(
      poverty_q == 1 ~ "Q1 (Lowest)",
      poverty_q == 2 ~ "Q2 (Low-Mid)",
      poverty_q == 3 ~ "Q3 (Mid-High)",
      poverty_q == 4 ~ "Q4 (Highest)"
    ) %>% factor(levels = c("Q1 (Lowest)", "Q2 (Low-Mid)", "Q3 (Mid-High)", "Q4 (Highest)")),
    
    income_q = ntile(median_household_income, 4),
    income_tier = case_when(
      income_q == 1 ~ "Q1 (Lowest)",
      income_q == 2 ~ "Q2 (Low-Mid)",
      income_q == 3 ~ "Q3 (Mid-High)",
      income_q == 4 ~ "Q4 (Highest)"
    ) %>% factor(levels = c("Q4 (Highest)", "Q3 (Mid-High)", "Q2 (Low-Mid)", "Q1 (Lowest)"))
  )

c3_snap <- df_corr_q %>%
  group_by(snap_tier) %>%
  summarise(BRT = mean(pct_gain_brt, na.rm = TRUE), LRT = mean(pct_gain_lrt, na.rm = TRUE)) %>%
  pivot_longer(-snap_tier, names_to = "Mode", values_to = "Gain") %>%
  ggplot(aes(x = snap_tier, y = Gain, fill = Mode)) +
  geom_col(position = "dodge", width = 0.7) +
  scale_fill_manual(values = c("BRT" = secondary_gradient_1[2], "LRT" = primary_gradient[2])) +
  theme_minimal() +
  labs(title = "SNAP Household Reliance", x = NULL, y = "Average Food Access Score Gain (%)")

c3_pov <- df_corr_q %>%
  group_by(poverty_tier) %>%
  summarise(BRT = mean(pct_gain_brt, na.rm = TRUE), LRT = mean(pct_gain_lrt, na.rm = TRUE)) %>%
  pivot_longer(-poverty_tier, names_to = "Mode", values_to = "Gain") %>%
  ggplot(aes(x = poverty_tier, y = Gain, fill = Mode)) +
  geom_col(position = "dodge", width = 0.7) +
  scale_fill_manual(values = c("BRT" = secondary_gradient_1[2], "LRT" = primary_gradient[2])) +
  theme_minimal() +
  labs(title = "Poverty Rate", x = NULL, y = NULL)

c3_inc <- df_corr_q %>%
  group_by(income_tier) %>%
  summarise(BRT = mean(pct_gain_brt, na.rm = TRUE), LRT = mean(pct_gain_lrt, na.rm = TRUE)) %>%
  pivot_longer(-income_tier, names_to = "Mode", values_to = "Gain") %>%
  ggplot(aes(x = income_tier, y = Gain, fill = Mode)) +
  geom_col(position = "dodge", width = 0.7) +
  scale_fill_manual(values = c("BRT" = secondary_gradient_1[2], "LRT" = primary_gradient[2])) +
  theme_minimal() +
  labs(title = "Median Household Income ", x = NULL, y = NULL)

chart3 <- c3_snap + c3_pov + c3_inc + plot_layout(guides = "collect") +
  plot_annotation(
    title = "Doubling to tripling food access score for all groups (BRT vs. Light Rail)",
    subtitle = "Peak gain in middle-high quartile"
  )
ggsave("visualization_output/snap_poverty_income_quartile.png", chart3, width = 16, height = 5.5, dpi = 200)

# ------------------------------------------------------------------------------
# 4. Top 5 Census Tracts by 0-Car Ownership in Red Line Catchment Area
# ------------------------------------------------------------------------------
top5_zero_car_catchment <- df_corr %>%
  arrange(desc(pct_zero_car_households)) %>%
  head(5) %>%
  mutate(
    text_label = paste0(NAMELSAD, "\n(", round(pct_zero_car_households, 1), "% 0-Car)")
  )

zero_car_chart <- top5_zero_car_catchment %>%
  select(GEOID, text_label,  BRT = pct_gain_brt, LRT = pct_gain_lrt) %>%
  pivot_longer(cols = c("BRT", "LRT"), names_to = "Scenario", values_to = "Score") %>%
  mutate(Scenario = factor(Scenario, levels = c("BRT", "LRT"))) %>%
  ggplot(aes(x = reorder(text_label, -Score), y = Score, fill = Scenario)) +
  geom_col(position = "dodge", width = 0.6) +
  scale_fill_manual(values = c("BRT" = secondary_gradient_1[1], "LRT" = primary_gradient[1])) +
  theme_minimal() +
  labs(
    title = "Large Gains in Top 5 Zero-Car Ownership Census Tracts",
    subtitle = "Comparing BRT and LRT Food Accessibility Scores Percentage Gain from Baseline",
    x = "5 Highest Zero-Car Rate Census Tracts in Red Line Catchment",
    y = "Food Access Score Gain (%)"
  )

ggsave("visualization_output/zero_car_chart.png", zero_car_chart, width = 12, height = 6, dpi = 200)


top5_snap_catchment <- df_corr %>%
  arrange(desc(pct_snap_households)) %>%
  head(5) %>%
  mutate(
    text_label = paste0(NAMELSAD, "\n(", round(pct_snap_households, 1), "% Snap Households)")
  )

snap_chart <- top5_snap_catchment %>%
  select(GEOID, text_label,  BRT = pct_gain_brt, LRT = pct_gain_lrt) %>%
  pivot_longer(cols = c("BRT", "LRT"), names_to = "Scenario", values_to = "Score") %>%
  mutate(Scenario = factor(Scenario, levels = c("BRT", "LRT"))) %>%
  ggplot(aes(x = reorder(text_label, -Score), y = Score, fill = Scenario)) +
  geom_col(position = "dodge", width = 0.6) +
  scale_fill_manual(values = c("BRT" = secondary_gradient_1[3], "LRT" = primary_gradient[3])) +
  theme_minimal() +
  labs(
    title = "Large Gains in Top 5 Snap Household Census Tracts",
    subtitle = "Comparing BRT and LRT Food Accessibility Scores Percentage Gain from Baseline",
    x = "5 Highest Snap Household Census Tracts in Red Line Catchment Area",
    y = "Food Access Score Gain (%)"
  )

ggsave("visualization_output/snap_chart.png", snap_chart, width = 12, height = 6, dpi = 200)


