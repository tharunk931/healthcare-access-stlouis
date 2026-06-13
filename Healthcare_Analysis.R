# ── 1. Load packages ─────────────────────────────────────
library(tidyverse)

# ── 2. Create simulated dataset ──────────────────────────
set.seed(42)
neighborhoods <- c("Baden", "Bevo Mill", "Carondelet", "Cherokee Street",
                   "Dutchtown", "Hyde Park", "Lindenwood Park", "North Hampton",
                   "Soulard", "The Gate District")

raw_data <- tibble(
  respondent_id     = 1:120,
  neighborhood      = sample(neighborhoods, 120, replace = TRUE),
  age               = sample(c(18:75, NA, NA, NA), 120, replace = TRUE),
  insurance         = sample(c("Yes", "No", "yes", "NO", "Y", NA), 120, replace = TRUE),
  last_visit_yrs    = sample(c(0:10, NA, NA, 99), 120, replace = TRUE),
  income_bracket    = sample(c("< $25k", "$25k-$50k", "$50k-$75k", "> $75k", NA), 120, replace = TRUE),
  transport_barrier = sample(c("Yes", "No", "Maybe", NA), 120, replace = TRUE),
  satisfaction      = sample(c(1:5, NA), 120, replace = TRUE),
  open_response     = sample(c(
    "Can't afford copays", "No car, clinic too far", "Work hours conflict",
    "Language barrier", "Bad experience before", "No issues",
    "Insurance denied claim", "Long wait times", NA
  ), 120, replace = TRUE)
)

# ── 3. Clean data ─────────────────────────────────────────
clean_data <- raw_data %>%
  mutate(
    insurance_clean = case_when(
      str_to_lower(insurance) %in% c("yes", "y") ~ "Insured",
      str_to_lower(insurance) %in% c("no")       ~ "Uninsured",
      TRUE                                        ~ NA_character_
    ),
    last_visit_yrs = if_else(last_visit_yrs == 99, NA_real_, as.numeric(last_visit_yrs)),
    transport_barrier = case_when(
      transport_barrier == "Yes" ~ "Yes",
      transport_barrier == "No"  ~ "No",
      TRUE                       ~ NA_character_
    ),
    access_risk = case_when(
      insurance_clean == "Uninsured" | last_visit_yrs >= 3 ~ "High Risk",
      insurance_clean == "Insured"  & last_visit_yrs < 3  ~ "Low Risk",
      TRUE                                                 ~ NA_character_
    )
  )

# ── 4. Quantitative analysis ──────────────────────────────

# Neighborhood risk ranking
neighborhood_risk <- clean_data %>%
  filter(!is.na(access_risk)) %>%
  count(neighborhood, access_risk) %>%
  group_by(neighborhood) %>%
  mutate(total = sum(n), pct = round(n / total * 100, 1)) %>%
  filter(access_risk == "High Risk") %>%
  arrange(desc(pct))

# Income vs access risk
income_risk <- clean_data %>%
  filter(!is.na(income_bracket), !is.na(access_risk)) %>%
  count(income_bracket, access_risk) %>%
  group_by(income_bracket) %>%
  mutate(total = sum(n), pct = round(n / total * 100, 1)) %>%
  filter(access_risk == "High Risk") %>%
  arrange(desc(pct))

# Chi-square test
chisq_table <- table(clean_data$transport_barrier, clean_data$access_risk)
chisq.test(chisq_table)

# ── 5. Qualitative coding ─────────────────────────────────
qual_coded <- clean_data %>%
  filter(!is.na(open_response)) %>%
  select(respondent_id, neighborhood, open_response) %>%
  mutate(
    theme = case_when(
      str_detect(open_response,
        regex("afford|copay|insurance|denied", ignore_case = TRUE)) ~ "Financial barrier",
      str_detect(open_response,
        regex("car|transport|far|distance",    ignore_case = TRUE)) ~ "Transportation barrier",
      str_detect(open_response,
        regex("work|hours|wait|time",          ignore_case = TRUE)) ~ "Time & access barrier",
      str_detect(open_response,
        regex("language",                      ignore_case = TRUE)) ~ "Language barrier",
      str_detect(open_response,
        regex("experience|bad|trust",          ignore_case = TRUE)) ~ "Trust & past experience",
      str_detect(open_response,
        regex("no issue|no issues",            ignore_case = TRUE)) ~ "No barrier",
      TRUE ~ "Uncoded"
    )
  )

# ── 6. Visualizations ─────────────────────────────────────
dir.create("charts", showWarnings = FALSE)

# Chart 1 — Neighborhood risk
chart1_data <- clean_data %>%
  filter(!is.na(access_risk)) %>%
  count(neighborhood, access_risk) %>%
  group_by(neighborhood) %>%
  mutate(total = sum(n), pct = round(n / total * 100, 1)) %>%
  filter(access_risk == "High Risk") %>%
  arrange(desc(pct))

ggsave("charts/chart1_neighborhood_risk.png",
  plot = ggplot(chart1_data, aes(x = reorder(neighborhood, pct), y = pct, fill = pct)) +
    geom_col() + coord_flip() +
    scale_fill_gradient(low = "#f7c59f", high = "#c0392b") +
    geom_text(aes(label = paste0(pct, "%")), hjust = -0.1, size = 3.5, color = "gray30") +
    scale_y_continuous(limits = c(0, 115)) +
    labs(title = "Healthcare access risk by neighborhood",
         subtitle = "% of respondents flagged as high risk",
         x = NULL, y = "% high risk",
         caption = "Source: CIAC Community Health Survey, 2024 (simulated)") +
    theme_minimal(base_size = 13) +
    theme(legend.position = "none",
          plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(color = "gray40"),
          plot.caption = element_text(color = "gray50")),
  width = 9, height = 5, dpi = 150)

# Chart 2 — Barrier themes
chart2_data <- qual_coded %>%
  filter(theme != "No barrier") %>%
  count(theme, sort = TRUE) %>%
  mutate(pct = round(n / sum(n) * 100, 1))

ggsave("charts/chart2_barrier_themes.png",
  plot = ggplot(chart2_data, aes(x = reorder(theme, n), y = n, fill = theme)) +
    geom_col(show.legend = FALSE) + coord_flip() +
    geom_text(aes(label = paste0(n, " responses (", pct, "%)")),
              hjust = -0.05, size = 3.5, color = "gray30") +
    scale_y_continuous(limits = c(0, 45)) +
    scale_fill_manual(values = c(
      "Time & access barrier"   = "#c0392b",
      "Financial barrier"       = "#e67e22",
      "Transportation barrier"  = "#f39c12",
      "Language barrier"        = "#27ae60",
      "Trust & past experience" = "#2980b9")) +
    labs(title = "Most common barriers reported by community members",
         subtitle = "Thematic coding of open-ended survey responses",
         x = NULL, y = "Number of responses",
         caption = "Source: CIAC Community Health Survey, 2024 (simulated)") +
    theme_minimal(base_size = 13) +
    theme(plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(color = "gray40"),
          plot.caption = element_text(color = "gray50")),
  width = 9, height = 5, dpi = 150)

# Chart 3 — Neighborhood heatmap
chart3_data <- qual_coded %>%
  filter(theme != "No barrier") %>%
  count(neighborhood, theme) %>%
  group_by(neighborhood) %>%
  mutate(pct = round(n / sum(n) * 100, 1))

ggsave("charts/chart3_neighborhood_heatmap.png",
  plot = ggplot(chart3_data, aes(x = theme, y = neighborhood, fill = pct)) +
    geom_tile(color = "white", linewidth = 0.5) +
    geom_text(aes(label = paste0(pct, "%")), size = 3, color = "white", fontface = "bold") +
    scale_fill_gradient(low = "#f7c59f", high = "#c0392b", name = "% of\nresponses") +
    labs(title = "Healthcare barriers by neighborhood",
         subtitle = "% of responses per neighborhood falling into each theme",
         x = NULL, y = NULL,
         caption = "Source: CIAC Community Health Survey, 2024 (simulated)") +
    theme_minimal(base_size = 12) +
    theme(axis.text.x = element_text(angle = 25, hjust = 1),
          plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(color = "gray40"),
          plot.caption = element_text(color = "gray50")),
  width = 10, height = 6, dpi = 150)

message("All charts saved successfully!")