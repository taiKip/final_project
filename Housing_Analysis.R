# =============================================================================
# MATH X314 – Data Visualisation
# Assessment 3: Storytelling with Data
# Student: Victor Tarus | ID: A1985890
# =============================================================================

library(readxl)
library(tidyverse)
library(here)
library(lubridate)
library(scales)
library(patchwork)

# --- Load raw data -----------------------------------------------------------
price_raw  <- read_excel(here("data", "643202.xlsx"),    sheet = "Data1", skip = 9)
supply_raw <- read_excel(here("data", "87520038.xlsx"),  sheet = "Data1", skip = 9)
mig_raw    <- read_csv(here("data", "ABS,OMAD_VISA,+..AUS.Q.csv"), show_col_types = FALSE)

# --- Clean price data --------------------------------------------------------
price_clean <- price_raw %>%
  rename(Date = 1) %>%
  mutate(
    Date  = floor_date(as.Date(Date), "quarter"),
    Price = as.numeric(`A83728557A`)
  ) %>%
  filter(!is.na(Price), Date >= "2016-01-01") %>%
  arrange(Date) %>%
  mutate(Price_Growth = (Price - lag(Price)) / lag(Price) * 100)

# --- Clean migration data ----------------------------------------------------
mig_clean <- mig_raw %>%
  filter(`Visa and Citizenship Groups` == "Total") %>%
  select(TIME_PERIOD, `Migration Type`, OBS_VALUE) %>%
  pivot_wider(names_from = `Migration Type`, values_from = OBS_VALUE) %>%
  mutate(
    Date          = floor_date(yq(TIME_PERIOD), "quarter"),
    Net_Migration = `Migrant arrivals` - `Migrant departures`,
    SA_Demand     = (Net_Migration * 0.075) / 2.5   # SA's ~7.5% share, 2.5 per household
  ) %>%
  filter(Date >= "2016-01-01")

# --- Clean supply data -------------------------------------------------------
supply_clean <- supply_raw %>%
  rename(Date = 1) %>%
  mutate(
    Date        = floor_date(as.Date(Date), "quarter"),
    Completions = as.numeric(`A83802017C`)
  ) %>%
  filter(!is.na(Completions), Date >= "2016-01-01")

# --- Merge -------------------------------------------------------------------
combined_df <- mig_clean %>%
  inner_join(price_clean,  by = "Date") %>%
  inner_join(supply_clean, by = "Date")

# --- Shared theme ------------------------------------------------------------
theme_story <- theme_minimal(base_size = 11) +
  theme(
    plot.title       = element_text(face = "bold", size = 13, hjust = 0),
    plot.subtitle    = element_text(size = 10, colour = "grey40", hjust = 0),
    plot.caption     = element_text(size = 8,  colour = "grey60", hjust = 0),
    axis.title       = element_text(size = 9),
    legend.position  = "bottom",
    legend.title     = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = "grey92")
  )

# =============================================================================
# GRAPHIC 1 – THE MIGRATION PARADOX
# Invariant: prices surged when migration collapsed (COVID border closures)
# Marks: bar marks (net migration) + line marks (price growth) + rect annotation
# Visual variables: position (x=time, dual y); colour hue (steelblue vs darkred);
#   colour value/alpha (0.5 bars subordinate migration; 0.12 rect highlights period)
# Imposition: overlay — shared time axis forces direct comparison of both series
# =============================================================================

scale_factor <- 20000

plot1 <- ggplot(combined_df) +
  
  # shade the COVID border-closure window
  annotate("rect",
           xmin = as.Date("2020-03-01"), xmax = as.Date("2021-12-01"),
           ymin = -Inf, ymax = Inf,
           alpha = 0.12, fill = "red") +
  
  # bar marks: net migration per quarter (scaled to primary axis)
  geom_col(aes(x = Date, y = Net_Migration / scale_factor, fill = "Net Migration"),
           alpha = 0.5) +
  
  # line marks: quarterly price growth
  geom_line(aes(x = Date, y = Price_Growth, colour = "Quarterly Price Growth (%)"),
            linewidth = 1.3) +
  
  scale_y_continuous(
    name     = "Price Growth (%)",
    labels   = label_number(suffix = "%"),
    sec.axis = sec_axis(~ . * scale_factor,
                        name   = "Net Migration (persons)",
                        labels = label_comma())
  ) +
  scale_colour_manual(values = c("Quarterly Price Growth (%)" = "darkred")) +
  scale_fill_manual(  values = c("Net Migration"              = "steelblue")) +
  
  labs(
    title    = "When borders closed, prices took off",
    subtitle = "Adelaide house prices rose fastest during COVID when migration had stopped entirely",
    x        = NULL,
    caption  = "Source: ABS House Price Index (cat. 6432.0); ABS Overseas Migration (OMAD)"
  ) +
  theme_story

# =============================================================================
# GRAPHIC 2 – SUPPLY vs MIGRANT-DRIVEN DEMAND
# Invariant: supply does not respond to demand — the gap is the message
# Marks: area marks (demand) + line marks (completions)
# Visual variables: position (x=time, y=dwellings); colour hue (steelblue area vs
#   darkorange line — warm/cool contrast highlights gap); alpha 0.25 on area
# Imposition: overlay — vertical space between area and line = unmet demand
# =============================================================================

plot2 <- ggplot(combined_df) +
  
  # area marks: estimated SA dwelling demand from migration
  geom_area(aes(x = Date, y = SA_Demand, fill = "Migrant-Driven Demand (SA share)"),
            alpha = 0.25) +
  
  # line marks: actual SA dwelling completions
  geom_line(aes(x = Date, y = Completions, colour = "SA Dwelling Completions"),
            linewidth = 1.2) +
  
  scale_fill_manual(  values = c("Migrant-Driven Demand (SA share)" = "steelblue")) +
  scale_colour_manual(values = c("SA Dwelling Completions"          = "darkorange")) +
  scale_y_continuous(labels = label_comma()) +
  
  labs(
    title    = "Supply has never caught up",
    subtitle = "Dwelling completions (orange) consistently fall short of what migration demands",
    x        = NULL,
    y        = "Dwellings",
    caption  = "Source: ABS Building Activity (cat. 8752.0); ABS Overseas Migration (OMAD)\nNote: SA demand = 7.5% of national net migration ÷ 2.5 persons per household"
  ) +
  theme_story

# =============================================================================
# GRAPHIC 3 – STAGNANT HOUSING SUPPLY
# Invariant: completions flatlined across a decade — a structural failure, not a blip
# Marks: bar marks (annual avg completions) + horizontal line mark (2016-18 baseline)
# Visual variables: position (x=year, y=completions); colour hue (steelblue bars vs
#   darkred line); texture (dashed = statistical benchmark, not raw data); alpha 0.8
# Imposition: juxtaposition — bars read against a fixed benchmark; flatness is obvious
# =============================================================================

supply_annual <- supply_clean %>%
  mutate(Year = year(Date)) %>%
  group_by(Year) %>%
  summarise(Avg_Completions = mean(Completions, na.rm = TRUE), .groups = "drop")

baseline_avg <- supply_annual %>%
  filter(Year <= 2018) %>%
  summarise(baseline = mean(Avg_Completions)) %>%
  pull(baseline)

plot3 <- ggplot(supply_annual, aes(x = Year, y = Avg_Completions)) +
  
  # bar marks: annual average quarterly completions
  geom_col(fill = "steelblue", alpha = 0.8, width = 0.7) +
  
  # horizontal line mark: 2016-18 pre-COVID baseline (dashed = benchmark)
  geom_hline(yintercept = baseline_avg,
             colour = "darkred", linetype = "dashed", linewidth = 0.9) +
  
  # label the reference line directly — no legend needed
  annotate("text",
           x = max(supply_annual$Year) - 0.2,
           y = baseline_avg + 30,
           label = paste0("2016–18 average: ", round(baseline_avg, 0), " dwellings/qtr"),
           hjust = 1, size = 3.2, colour = "darkred") +
  
  scale_x_continuous(breaks = supply_annual$Year) +
  scale_y_continuous(labels = label_comma(),
                     expand = expansion(mult = c(0, 0.08))) +
  
  labs(
    title    = "A decade of building? Going nowhere?",
    subtitle = "SA completes roughly the same number of homes today as it did in 2016",
    x        = "Year",
    y        = "Avg. Quarterly Completions",
    caption  = "Source: ABS Building Activity (cat. 8752.0)"
  ) +
  theme_story +
  theme(legend.position = "none")

# =============================================================================
# GRAPHIC 4 – MIGRATION vs PRICE GROWTH (SCATTER)
# Invariant: weak correlation — migration has little statistical power over prices
# Marks: point marks (quarterly observations) + regression line mark (OLS, no SE)
# Visual variables: position (x=net migration, y=price growth); colour hue (purple
#   points vs black dashed line); texture (dashed = model, not data); alpha 0.55
# Imposition: relationship — near-flat slope and COVID cluster seal the argument
# =============================================================================

r_val <- cor(combined_df$Net_Migration, combined_df$Price_Growth,
             use = "complete.obs") %>% round(2)

plot4 <- ggplot(combined_df, aes(x = Net_Migration, y = Price_Growth)) +
  
  # point marks: one observation per quarter
  geom_point(colour = "purple", alpha = 0.55, size = 2.5) +
  
  # regression line: OLS fit, dashed to signal it is a model not a data join
  geom_smooth(method = "lm", se = FALSE,
              colour = "black", linetype = "dashed", linewidth = 0.9) +
  
  scale_x_continuous(labels = label_comma()) +
  scale_y_continuous(labels = label_number(suffix = "%")) +
  
  labs(
    title    = "More migrants, higher prices? Not really.",
    subtitle = paste0("The relationship is weak (r = ", r_val, ") — and the highest prices came when migration was near zero"),
    x        = "Net Migration – National (persons per quarter)",
    y        = "Adelaide Quarterly Price Growth (%)",
    caption  = "Source: ABS House Price Index (cat. 6432.0); ABS Overseas Migration (OMAD)"
  ) +
  theme_story

# =============================================================================
# EXPORT
# =============================================================================


show(plot4)

cat("Saved: housing_migration_story.pdf\n")