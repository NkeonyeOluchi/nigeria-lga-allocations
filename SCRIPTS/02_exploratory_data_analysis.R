# ============================================================
# PROJECT: Fiscal Transfers to Local Governments in Nigeria
# PERIOD: May 1999 - March 2026
# STAGE: Exploratory Data Analysis
#
# PURPOSE:
# To examine trends and distribution of monthly FAAC
# allocations across Nigeria's 774 local governments.
#
# SCRIPT: 02_exploratory_data_analysis.R
# ============================================================


# ------------------------------------------------------------
# 1. LOAD PACKAGES AND DATA
# ------------------------------------------------------------

library(dplyr)
library(ggplot2)

# Load the prepared long-format dataset
faac_long <- readRDS("DATA/faac_long_cleaned.rds")


# ------------------------------------------------------------
# 2. INITIAL EXAMINATION OF ALLOCATION VALUES
# ------------------------------------------------------------

# Examine the distribution of allocation values
summary(faac_long$allocation)


# ------------------------------------------------------------
# 3. IDENTIFY LGAS WITH MINIMUM AND MAXIMUM ALLOCATIONS
# ------------------------------------------------------------

extreme_allocations <- bind_rows(
  
  faac_long %>%
    slice_min(allocation, n = 1, with_ties = TRUE) %>%
    mutate(extreme = "Minimum"),
  
  faac_long %>%
    slice_max(allocation, n = 1, with_ties = TRUE) %>%
    mutate(extreme = "Maximum")
  
) %>%
  select(
    extreme, state_lga, state, lga, zone,
    month, year, allocation
  )

# Display the results
extreme_allocations
# ------------------------------------------------------------
# 4. CALCULATE TOTAL MONTHLY FAAC ALLOCATIONS
# ------------------------------------------------------------

monthly_totals <- faac_long %>%
  group_by(month) %>%
  summarise(
    total_allocation = sum(allocation, na.rm = TRUE),
    lga_count = n_distinct(state_lga),
    .groups = "drop"
  )

# Examine the first six monthly observations
head(monthly_totals)


# ------------------------------------------------------------
# 5. VALIDATE MONTHLY AGGREGATION
# ------------------------------------------------------------

# Number of monthly observations
nrow(monthly_totals)

# Date coverage
range(monthly_totals$month)

# Confirm the number of LGAs represented each month
table(monthly_totals$lga_count)annual_totals <- monthly_totals %>%
  mutate(year = format(month, "%Y")) %>%
  group_by(year) %>%
  summarise(
    annual_allocation = sum(total_allocation, na.rm = TRUE),
    months_covered = n_distinct(month),
    .groups = "drop"
  )
# ------------------------------------------------------------
# 6. CALCULATE ANNUAL FAAC ALLOCATIONS
# ------------------------------------------------------------

annual_totals <- monthly_totals %>%
  mutate(year = format(month, "%Y")) %>%
  group_by(year) %>%
  summarise(
    annual_allocation = sum(total_allocation, na.rm = TRUE),
    months_covered = n_distinct(month),
    .groups = "drop"
  )

# Examine the earliest and latest years
head(annual_totals)
tail(annual_totals)
# ------------------------------------------------------------
# 7. CALCULATE YEAR-ON-YEAR PERCENTAGE CHANGE
# ------------------------------------------------------------

annual_growth <- annual_totals %>%
  mutate(year = as.integer(year)) %>%
  filter(year >= 2000, year <= 2025) %>%
  arrange(year) %>%
  mutate(
    previous_year_allocation = lag(annual_allocation),
    yoy_change_pct = (
      (annual_allocation / previous_year_allocation) - 1
    ) * 100
  )

# Examine the earliest and latest growth rates
head(annual_growth, 6)
tail(annual_growth, 6)
# ------------------------------------------------------------
# 8. IDENTIFY YEARS WITH HIGHEST AND LOWEST ANNUAL GROWTH
# ------------------------------------------------------------

# Identify the year with the highest growth rate
highest_growth <- annual_growth %>%
  filter(!is.na(yoy_change_pct)) %>%
  slice_max(yoy_change_pct, n = 1, with_ties = TRUE)

# Identify the year with the lowest growth rate
lowest_growth <- annual_growth %>%
  filter(!is.na(yoy_change_pct)) %>%
  slice_min(yoy_change_pct, n = 1, with_ties = TRUE)

# Display results
highest_growth
lowest_growth
# ------------------------------------------------------------
# 9. VISUALISE ANNUAL FAAC ALLOCATION TRENDS
# ------------------------------------------------------------
annual_totals %>%
  filter(months_covered == 12) %>%
  ggplot(aes(x = as.integer(year), y = annual_allocation)) +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = seq(2000, 2025, by = 5)) +
  scale_y_continuous(
    labels = scales::label_number(
      scale = 1e-12,
      suffix = " trillion"
    )
  ) +
  labs(
    title = "Annual FAAC Allocations to Local Governments, 2000–2025",
    subtitle = "Nominal allocations for complete calendar years only",
    x = "Year",
    y = "Total allocation (₦ trillion)"
  ) +
  theme_minimal()
# Save annual allocation chart
ggsave(
  "FIGURES/annual_faac_allocations_2000_2025.png",
  width = 10,
  height = 6,
  dpi = 300
)
# ------------------------------------------------------------
# 10. VISUALISE YEAR-ON-YEAR GROWTH IN FAAC ALLOCATIONS
# ------------------------------------------------------------

annual_growth %>%
  filter(!is.na(yoy_change_pct)) %>%
  ggplot(aes(x = year, y = yoy_change_pct)) +
  geom_col(fill = "#27408B") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_x_continuous(
    breaks = seq(2001, 2025, by = 2)
  ) +
  labs(
    title = "Year-on-Year Growth in FAAC Allocations, 2001–2025",
    subtitle = "Annual percentage change in nominal allocations",
    x = "Year",
    y = "Growth rate (%)"
  ) +
  theme_minimal()


# Save the year-on-year growth chart
ggsave(
  "FIGURES/faac_annual_growth_2001_2025.png",
  width = 10,
  height = 6,
  dpi = 300
)
# ------------------------------------------------------------
# 11. ANALYSE FAAC ALLOCATIONS BY GEOPOLITICAL ZONE
# ------------------------------------------------------------

zone_summary <- faac_long %>%
  group_by(zone) %>%
  summarise(
    total_allocation = sum(allocation, na.rm = TRUE),
    number_of_lgas = n_distinct(state_lga),
    months_covered = n_distinct(month),
    mean_allocation_per_lga_month = mean(allocation, na.rm = TRUE),
    median_allocation_per_lga_month = median(allocation, na.rm = TRUE),
    .groups = "drop"
  )

# Display the complete summary
print(zone_summary, width = Inf)
# ------------------------------------------------------------
# 11.1. VISUALISE TOTAL FAAC ALLOCATIONS BY GEOPOLITICAL ZONE
# ------------------------------------------------------------

zone_summary %>%
  ggplot(aes(
    x = reorder(zone, total_allocation),
    y = total_allocation
  )) +
  geom_col(fill = "#27408B") +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(
      scale = 1e-12,
      suffix = " trillion"
    )
  ) +
  labs(
    title = "Total FAAC Allocations by Geopolitical Zone",
    subtitle = "Cumulative nominal allocations, May 1999 to March 2026",
    x = "Geopolitical zone",
    y = "Total allocation (trillion naira)"
  ) +
  theme_minimal()
# ------------------------------------------------------------
# 11.2. VISUALISE AVERAGE MONTHLY FAAC ALLOCATION PER LGA
# BY GEOPOLITICAL ZONE
# ------------------------------------------------------------

zone_summary %>%
  ggplot(aes(
    x = reorder(zone, mean_allocation_per_lga_month),
    y = mean_allocation_per_lga_month
  )) +
  geom_col(fill = "#27408B") +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(
      scale = 1e-6,
      suffix = " million"
    )
  ) +
  labs(
    title = "Average Monthly FAAC Allocation per LGA by Geopolitical Zone",
    subtitle = "Mean nominal allocation per LGA, May 1999 to March 2026",
    x = "Geopolitical zone",
    y = "Average allocation (million naira)"
  ) +
  theme_minimal()
# Save average allocation per LGA chart
ggsave(
  "FIGURES/average_faac_allocation_per_lga_by_zone.png",
  width = 10,
  height = 6,
  dpi = 300
)
# ------------------------------------------------------------
# 11.3. CALCULATE ANNUAL FAAC ALLOCATIONS BY GEOPOLITICAL ZONE
# ------------------------------------------------------------

zone_annual <- faac_long %>%
  group_by(zone, year) %>%
  summarise(
    annual_allocation = sum(allocation, na.rm = TRUE),
    number_of_lgas = n_distinct(state_lga),
    months_covered = n_distinct(month),
    .groups = "drop"
  )

# Examine the first and last observations
head(zone_annual, 12)
tail(zone_annual, 12)
# ------------------------------------------------------------
# 11.4. VISUALISE ANNUAL FAAC ALLOCATION TRENDS BY
# GEOPOLITICAL ZONE
# ------------------------------------------------------------

zone_annual %>%
  filter(months_covered == 12) %>%
  ggplot(aes(
    x = as.integer(year),
    y = annual_allocation
  )) +
  geom_line(color = "#27408B", linewidth = 0.9) +
  geom_point(color = "#27408B", size = 1.5) +
  facet_wrap(~zone, scales = "free_y", ncol = 2) +
  scale_x_continuous(
    breaks = seq(2000, 2025, by = 5)
  ) +
  scale_y_continuous(
    labels = scales::label_number(
      scale = 1e-12,
      suffix = " trillion"
    )
  ) +
  labs(
    title = "Annual FAAC Allocations by Geopolitical Zone, 2000–2025",
    subtitle = "Nominal allocations for complete calendar years only",
    x = "Year",
    y = "Total allocation (trillion naira)"
  ) +
  theme_minimal()
# Save annual allocation trends by geopolitical zone
ggsave(
  "FIGURES/annual_faac_trends_by_geopolitical_zone.png",
  width = 12,
  height = 8,
  dpi = 300
)
# ------------------------------------------------------------
# 12.1. CALCULATE FAAC ALLOCATION STATISTICS BY STATE
# ------------------------------------------------------------

state_summary <- faac_long %>%
  group_by(state) %>%
  summarise(
    total_allocation = sum(allocation, na.rm = TRUE),
    number_of_lgas = n_distinct(state_lga),
    months_covered = n_distinct(month),
    mean_allocation_per_lga_month = mean(allocation, na.rm = TRUE),
    median_allocation_per_lga_month = median(allocation, na.rm = TRUE),
    .groups = "drop"
  )

# Display allocation statistics for all states and the FCT
print(state_summary, n = Inf, width = Inf)
# ------------------------------------------------------------
# 12.2. RANK STATES BY CUMULATIVE FAAC ALLOCATIONS
# ------------------------------------------------------------

# Ten states with the highest cumulative allocations
state_summary %>%
  arrange(desc(total_allocation)) %>%
  slice_head(n = 10) %>%
  select(state, total_allocation, number_of_lgas)

# Ten states with the lowest cumulative allocations
state_summary %>%
  arrange(total_allocation) %>%
  slice_head(n = 10) %>%
  select(state, total_allocation, number_of_lgas)
# ------------------------------------------------------------
# 12.3. RANK STATES BY AVERAGE ALLOCATION PER LGA
# ------------------------------------------------------------

# Ten states with the highest average allocation per LGA
state_summary %>%
  arrange(desc(mean_allocation_per_lga_month)) %>%
  slice_head(n = 10) %>%
  select(state, mean_allocation_per_lga_month, number_of_lgas)

# Ten states with the lowest average allocation per LGA
state_summary %>%
  arrange(mean_allocation_per_lga_month) %>%
  slice_head(n = 10) %>%
  select(state, mean_allocation_per_lga_month, number_of_lgas)
# ------------------------------------------------------------
# 12.4. VISUALISE TOP 10 STATES BY AVERAGE ALLOCATION PER LGA
# ------------------------------------------------------------

top_10_states <- state_summary %>%
  slice_max(
    mean_allocation_per_lga_month,
    n = 10,
    with_ties = FALSE
  )

top_10_states %>%
  ggplot(aes(
    x = reorder(state, mean_allocation_per_lga_month),
    y = mean_allocation_per_lga_month
  )) +
  geom_col(fill = "#27408B") +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(
      scale = 1e-6,
      suffix = " million"
    )
  ) +
  labs(
    title = "Top 10 States by Average FAAC Allocation per LGA",
    subtitle = "Mean monthly nominal allocation, May 1999 to March 2026",
    x = "State",
    y = "Average allocation (million naira)"
  ) +
  theme_minimal()
# Save top 10 states chart
ggsave(
  "FIGURES/top_10_states_average_faac_allocation.png",
  width = 10,
  height = 7,
  dpi = 300
)
# ------------------------------------------------------------
# 12.5. VISUALISE BOTTOM 10 STATES BY AVERAGE ALLOCATION PER LGA
# ------------------------------------------------------------

bottom_10_states <- state_summary %>%
  slice_min(
    mean_allocation_per_lga_month,
    n = 10,
    with_ties = FALSE
  )

bottom_10_states %>%
  ggplot(aes(
    x = reorder(state, mean_allocation_per_lga_month),
    y = mean_allocation_per_lga_month
  )) +
  geom_col(fill = "#27408B") +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(
      scale = 1e-6,
      suffix = " million"
    )
  ) +
  labs(
    title = "Bottom 10 States by Average FAAC Allocation per LGA",
    subtitle = "Mean monthly nominal allocation, May 1999 to March 2026",
    x = "State",
    y = "Average allocation (million naira)"
  ) +
  theme_minimal()
# Save bottom 10 states chart
ggsave(
  "FIGURES/bottom_10_states_average_faac_allocation.png",
  width = 10,
  height = 7,
  dpi = 300
)
# ------------------------------------------------------------
# 12.6. CALCULATE ANNUAL FAAC ALLOCATIONS BY STATE
# ------------------------------------------------------------

state_annual <- faac_long %>%
  group_by(state, year) %>%
  summarise(
    annual_allocation = sum(allocation, na.rm = TRUE),
    number_of_lgas = n_distinct(state_lga),
    months_covered = n_distinct(month),
    .groups = "drop"
  )

# Examine the first and last observations
head(state_annual, 10)
tail(state_annual, 10)


# ------------------------------------------------------------
# 12.6.1. VALIDATE STATE-LEVEL ANNUAL TOTALS
# ------------------------------------------------------------

state_annual %>%
  group_by(year) %>%
  summarise(
    state_total = sum(annual_allocation, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(
    annual_totals %>%
      select(year, national_total = annual_allocation),
    by = "year"
  ) %>%
  summarise(
    maximum_difference = max(
      abs(state_total - national_total),
      na.rm = TRUE
    )
  )
# ------------------------------------------------------------
# 12.7. HEATMAP OF ANNUAL FAAC ALLOCATIONS ACROSS STATES
# ------------------------------------------------------------

state_annual %>%
  filter(
    months_covered == 12,
    as.integer(year) >= 2000,
    as.integer(year) <= 2025
  ) %>%
  ggplot(aes(
    x = as.integer(year),
    y = reorder(state, annual_allocation, FUN = mean),
    fill = annual_allocation
  )) +
  geom_tile(color = "white", linewidth = 0.2) +
  scale_x_continuous(
    breaks = seq(2000, 2025, by = 5)
  ) +
  scale_fill_gradient(
    low = "#E8EDF7",
    high = "#27408B",
    trans = "log10",
    breaks = c(1e9, 1e10, 1e11, 4e11),
    labels = c("1", "10", "100", "400")
  ) +
  labs(
    title = "Annual FAAC Allocations Across Nigerian States, 2000–2025",
    subtitle = "Nominal allocations for complete calendar years only",
    x = "Year",
    y = "State",
    fill = "Allocation (₦ billion)"
  ) +
  theme_minimal()


# Save the state-level allocation heatmap
ggsave(
  "FIGURES/state_annual_faac_allocation_heatmap.png",
  width = 14,
  height = 10,
  dpi = 300
)

# ------------------------------------------------------------
# 12.8. MAP CUMULATIVE FAAC ALLOCATIONS ACROSS NIGERIAN STATES
# ------------------------------------------------------------

# Load the geographical boundaries package
library(geobounds)


# Retrieve Nigeria's state-level geographical boundaries
nigeria_states <- gb_get_adm1(
  "Nigeria",
  simplified = TRUE
)


# Check the number of geographical units
nrow(nigeria_states)


# Inspect the geographical data columns
names(nigeria_states)


# Standardise the FCT name to match the FAAC dataset
nigeria_states <- nigeria_states %>%
  mutate(
    state = if_else(
      shapeName == "Abuja Federal Capital Territory",
      "FCT",
      shapeName
    )
  )


# Check that all state names match the FAAC dataset
setdiff(state_summary$state, nigeria_states$state)

# Save the retrieved geographical boundaries
saveRDS(
  nigeria_states,
  "DATA/nigeria_states_boundaries.rds"
)


# Join geographical boundaries to state allocation data
nigeria_map <- nigeria_states %>%
  left_join(state_summary, by = "state")


# Validate the joined geographical dataset
nrow(nigeria_map)

sum(is.na(nigeria_map$total_allocation))


# ------------------------------------------------------------
# CREATE NIGERIA CHOROPLETH MAP
# ------------------------------------------------------------

nigeria_choropleth <- ggplot() +
  geom_sf(
    data = nigeria_map,
    aes(fill = total_allocation),
    color = "white",
    linewidth = 0.3
  ) +
  scale_fill_gradient(
    low = "#E8EDF7",
    high = "#27408B",
    breaks = c(0.5e12, 1e12, 1.5e12, 2e12, 2.5e12),
    labels = c("0.5", "1.0", "1.5", "2.0", "2.5")
  ) +
  labs(
    title = "Cumulative FAAC Allocations Across Nigerian States",
    subtitle = "Total allocations to local governments, May 1999 to March 2026",
    fill = "Allocation (₦ trillion)"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 15, face = "bold"),
    plot.subtitle = element_text(size = 10),
    legend.position = "right"
  )


# Display the final map
print(nigeria_choropleth)


# ------------------------------------------------------------
# EXPORT NIGERIA CHOROPLETH MAP
# ------------------------------------------------------------

ggsave(
  "FIGURES/nigeria_faac_allocation_choropleth.png",
  plot = nigeria_choropleth,
  width = 12,
  height = 9,
  dpi = 300
)

# ------------------------------------------------------------
# 13. LGA-LEVEL ANALYSIS
# ------------------------------------------------------------

# 13.1. ALLOCATION PROFILE OF THE 774 LGAs

lga_summary <- faac_long %>%
  group_by(state_lga, state, lga, zone) %>%
  summarise(
    total_allocation = sum(allocation, na.rm = TRUE),
    mean_monthly_allocation = mean(allocation, na.rm = TRUE),
    median_monthly_allocation = median(allocation, na.rm = TRUE),
    months_covered = n_distinct(month),
    .groups = "drop"
  )

# Check the dimensions of the summary
dim(lga_summary)

# Check monthly coverage across LGAs
summary(lga_summary$months_covered)

# Inspect the first 10 LGAs
print(head(lga_summary, 10), width = Inf)

# Check for missing values
colSums(is.na(lga_summary))

# ------------------------------------------------------------
# 13.2. RANKING LGAs BY CUMULATIVE FAAC ALLOCATION
# ------------------------------------------------------------

# Top 10 LGAs by cumulative allocation

top_10_lgas_total <- lga_summary %>%
  slice_max(
    order_by = total_allocation,
    n = 10,
    with_ties = FALSE
  )

print(top_10_lgas_total, width = Inf)


# Bottom 10 LGAs by cumulative allocation

bottom_10_lgas_total <- lga_summary %>%
  slice_min(
    order_by = total_allocation,
    n = 10,
    with_ties = FALSE
  )

print(bottom_10_lgas_total, width = Inf)


# Top 10 LGAs by average monthly allocation

top_10_lgas_average <- lga_summary %>%
  slice_max(
    order_by = mean_monthly_allocation,
    n = 10,
    with_ties = FALSE
  )

print(top_10_lgas_average, width = Inf)


# Bottom 10 LGAs by average monthly allocation

bottom_10_lgas_average <- lga_summary %>%
  slice_min(
    order_by = mean_monthly_allocation,
    n = 10,
    with_ties = FALSE
  )

print(bottom_10_lgas_average, width = Inf)


# Top 10 LGAs by cumulative allocation: chart

top_10_total_plot <- ggplot(
  top_10_lgas_total,
  aes(
    x = reorder(lga, total_allocation),
    y = total_allocation
  )
) +
  geom_col(fill = "#27408B", width = 0.7) +
  coord_flip() +
  scale_y_continuous(
    labels = label_number(
      scale = 1e-9,
      suffix = "bn",
      accuracy = 0.1
    )
  ) +
  labs(
    title = "Top 10 LGAs by Cumulative FAAC Allocation",
    subtitle = "May 1999 to March 2026",
    x = NULL,
    y = "Total Allocation (₦ billion)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10),
    axis.text.y = element_text(size = 10),
    panel.grid.major.y = element_blank()
  )

print(top_10_total_plot)


# Bottom 10 LGAs by cumulative allocation: chart

bottom_10_total_plot <- ggplot(
  bottom_10_lgas_total,
  aes(
    x = reorder(lga, total_allocation),
    y = total_allocation
  )
) +
  geom_col(fill = "#27408B", width = 0.7) +
  coord_flip() +
  scale_y_continuous(
    labels = label_number(
      scale = 1e-9,
      suffix = "bn",
      accuracy = 0.1
    )
  ) +
  labs(
    title = "Bottom 10 LGAs by Cumulative FAAC Allocation",
    subtitle = "May 1999 to March 2026",
    x = NULL,
    y = "Total Allocation (₦ billion)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10),
    axis.text.y = element_text(size = 10),
    panel.grid.major.y = element_blank()
  )

print(bottom_10_total_plot)


# Save both charts

ggsave(
  "FIGURES/top_10_lgas_cumulative_faac_allocation.png",
  plot = top_10_total_plot,
  width = 11,
  height = 7,
  dpi = 300
)

ggsave(
  "FIGURES/bottom_10_lgas_cumulative_faac_allocation.png",
  plot = bottom_10_total_plot,
  width = 11,
  height = 7,
  dpi = 300
)

# ------------------------------------------------------------
# 13.3. DISTRIBUTION OF FAAC ALLOCATIONS ACROSS LGAs
# ------------------------------------------------------------

# 13.3.1. Descriptive statistics

summary(lga_summary$mean_monthly_allocation)

sd(lga_summary$mean_monthly_allocation)


# 13.3.2. Histogram of average monthly allocations

lga_distribution_plot <- ggplot(
  lga_summary,
  aes(x = mean_monthly_allocation)
) +
  geom_histogram(
    bins = 30,
    fill = "#27408B",
    color = "white"
  ) +
  scale_x_continuous(
    labels = label_number(
      scale = 1e-6,
      suffix = "m",
      accuracy = 1
    )
  ) +
  labs(
    title = "Distribution of Average Monthly FAAC Allocations Across LGAs",
    subtitle = "May 1999 to March 2026",
    x = "Average Monthly Allocation (₦ million)",
    y = "Number of LGAs"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10)
  )

print(lga_distribution_plot)


# 13.3.3. Boxplot of average monthly allocations

lga_boxplot <- ggplot(
  lga_summary,
  aes(y = mean_monthly_allocation)
) +
  geom_boxplot(
    fill = "#27408B",
    color = "black",
    width = 0.4,
    outlier.color = "red",
    outlier.size = 2
  ) +
  scale_y_continuous(
    labels = label_number(
      scale = 1e-6,
      suffix = "m",
      accuracy = 1
    )
  ) +
  labs(
    title = "Distribution of Average Monthly FAAC Allocations Across LGAs",
    subtitle = "May 1999 to March 2026",
    x = NULL,
    y = "Average Monthly Allocation (₦ million)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )

print(lga_boxplot)


# 13.3.4. Calculate statistical outlier thresholds using IQR

Q1 <- quantile(
  lga_summary$mean_monthly_allocation,
  0.25
)

Q3 <- quantile(
  lga_summary$mean_monthly_allocation,
  0.75
)

IQR_value <- IQR(
  lga_summary$mean_monthly_allocation
)

upper_limit <- Q3 + (1.5 * IQR_value)

lower_limit <- Q1 - (1.5 * IQR_value)

upper_limit
lower_limit


# 13.3.5. Identify upper and lower outliers

upper_outliers <- lga_summary %>%
  filter(mean_monthly_allocation > upper_limit) %>%
  arrange(desc(mean_monthly_allocation))

lower_outliers <- lga_summary %>%
  filter(mean_monthly_allocation < lower_limit) %>%
  arrange(mean_monthly_allocation)

print(upper_outliers, n = Inf, width = Inf)

print(lower_outliers, n = Inf, width = Inf)


# 13.3.6. Count and calculate percentage of outliers

number_of_upper_outliers <- nrow(upper_outliers)

number_of_lower_outliers <- nrow(lower_outliers)

percentage_of_upper_outliers <- (
  number_of_upper_outliers / nrow(lga_summary)
) * 100

percentage_of_lower_outliers <- (
  number_of_lower_outliers / nrow(lga_summary)
) * 100

number_of_upper_outliers
number_of_lower_outliers

percentage_of_upper_outliers
percentage_of_lower_outliers


# 13.3.7. Combine all statistical outliers

lga_outliers <- bind_rows(
  upper_outliers,
  lower_outliers
) %>%
  arrange(desc(mean_monthly_allocation))

print(lga_outliers, n = Inf, width = Inf)


# 13.3.8. Count outlier LGAs by state

outliers_by_state <- lga_outliers %>%
  count(state, name = "number_of_outlier_lgas") %>%
  arrange(desc(number_of_outlier_lgas))

print(outliers_by_state, n = Inf)


# 13.3.9. Compare upper outliers with other LGAs

lga_outlier_comparison <- lga_summary %>%
  mutate(
    allocation_group = if_else(
      mean_monthly_allocation > upper_limit,
      "Upper outliers",
      "Other LGAs"
    )
  ) %>%
  group_by(allocation_group) %>%
  summarise(
    number_of_lgas = n(),
    mean_allocation = mean(mean_monthly_allocation),
    median_allocation = median(mean_monthly_allocation),
    minimum_allocation = min(mean_monthly_allocation),
    maximum_allocation = max(mean_monthly_allocation),
    .groups = "drop"
  )

print(lga_outlier_comparison, width = Inf)


# 13.3.10. Chart showing the geographical distribution of outliers

outliers_by_state_plot <- ggplot(
  outliers_by_state,
  aes(
    x = reorder(state, number_of_outlier_lgas),
    y = number_of_outlier_lgas
  )
) +
  geom_col(
    fill = "#27408B",
    width = 0.7
  ) +
  coord_flip() +
  labs(
    title = "Distribution of High-Allocation Outlier LGAs by State",
    subtitle = "Number of LGAs exceeding the upper IQR threshold",
    x = NULL,
    y = "Number of Outlier LGAs"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10),
    panel.grid.major.y = element_blank()
  )

print(outliers_by_state_plot)


# 13.3.11. Save distribution charts

ggsave(
  "FIGURES/lga_allocation_distribution_histogram.png",
  plot = lga_distribution_plot,
  width = 11,
  height = 7,
  dpi = 300
)

ggsave(
  "FIGURES/lga_allocation_distribution_boxplot.png",
  plot = lga_boxplot,
  width = 11,
  height = 7,
  dpi = 300
)

ggsave(
  "FIGURES/lga_allocation_outliers_by_state.png",
  plot = outliers_by_state_plot,
  width = 11,
  height = 8,
  dpi = 300
)

# ============================================================
# 13.4. ANNUAL TRENDS IN LGA FAAC ALLOCATIONS, 2000–2025
# ============================================================


# 13.4.1. Calculate annual mean and median LGA allocations

lga_annual_average <- lga_annual %>%
  group_by(year) %>%
  summarise(
    mean_lga_allocation = mean(annual_allocation, na.rm = TRUE),
    median_lga_allocation = median(annual_allocation, na.rm = TRUE),
    .groups = "drop"
  )

# Inspect annual mean and median allocations

print(lga_annual_average, n = Inf)


# 13.4.2. Calculate year-on-year growth in mean and median allocations

lga_annual_growth <- lga_annual_average %>%
  arrange(as.integer(year)) %>%
  mutate(
    mean_growth_rate = (
      mean_lga_allocation / lag(mean_lga_allocation) - 1
    ) * 100,
    median_growth_rate = (
      median_lga_allocation / lag(median_lga_allocation) - 1
    ) * 100
  )

# Inspect annual growth rates

print(lga_annual_growth, n = Inf)


# 13.4.3. Calculate year-on-year growth for individual LGAs

lga_yearly_growth <- lga_annual %>%
  arrange(state_lga, as.integer(year)) %>%
  group_by(state_lga) %>%
  mutate(
    previous_year_allocation = lag(annual_allocation),
    annual_growth_rate = (
      annual_allocation / previous_year_allocation - 1
    ) * 100
  ) %>%
  ungroup()

# Inspect individual LGA growth rates

print(lga_yearly_growth, n = 20)


# 13.4.4. Summarise annual growth across all LGAs

lga_growth_summary <- lga_yearly_growth %>%
  filter(!is.na(annual_growth_rate)) %>%
  group_by(year) %>%
  summarise(
    mean_growth = mean(annual_growth_rate, na.rm = TRUE),
    median_growth = median(annual_growth_rate, na.rm = TRUE),
    minimum_growth = min(annual_growth_rate, na.rm = TRUE),
    maximum_growth = max(annual_growth_rate, na.rm = TRUE),
    lgas_with_increases = sum(annual_growth_rate > 0),
    lgas_with_decreases = sum(annual_growth_rate < 0),
    .groups = "drop"
  )

# Inspect annual growth summary

print(lga_growth_summary, n = Inf)


# 13.4.5. Visualise annual growth in LGA FAAC allocations

lga_growth_trend_plot <- ggplot(
  lga_growth_summary,
  aes(
    x = as.integer(year),
    y = mean_growth
  )
) +
  geom_line(
    colour = "#27408B",
    linewidth = 1
  ) +
  geom_point(
    colour = "#27408B",
    size = 2
  ) +
  geom_hline(
    yintercept = 0,
    colour = "grey40",
    linetype = "dotted"
  ) +
  scale_x_continuous(
    breaks = seq(2001, 2025, by = 2)
  ) +
  labs(
    title = "Annual Growth in LGA FAAC Allocations, 2001–2025",
    subtitle = "Year-on-year percentage change in mean LGA allocations",
    x = "Year",
    y = "Annual growth rate (%)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10)
  )

# Display chart

print(lga_growth_trend_plot)


# 13.4.6. Save annual growth chart

ggsave(
  "FIGURES/lga_annual_growth_trend.png",
  plot = lga_growth_trend_plot,
  width = 11,
  height = 7,
  dpi = 300
)

