# 1. Load Libraries
library(readxl)
library(tidyverse)
library(here)
library(lubridate)
library(gridExtra)

# 2. Load Raw Data (Using your specific directory structure)
price_raw  <- read_excel(here("data", "643202.xlsx"), sheet = "Data1", skip = 9)
supply_raw <- read_excel(here("data", "87520038.xlsx"), sheet = "Data1", skip = 9)
mig_raw    <- read_csv(here("data", "ABS,OMAD_VISA,+..AUS.Q.csv"), show_col_types = FALSE)

# =========================================================
# 3. DATA CLEANING & DATE NORMALIZATION
# =========================================================

# --- Clean Price Data ---
price_clean <- price_raw %>%
  rename(Date = 1) %>%
  mutate(Date = floor_date(as.Date(Date), "quarter"), # Forces to 1st of quarter
         Price = as.numeric(`A83728557A`),
         Price_Growth = (Price - lag(Price)) / lag(Price) * 100) %>%
  filter(!is.na(Price), Date >= "2016-01-01")

# --- Clean Migration Data ---
mig_clean <- mig_raw %>%
  filter(`Visa and Citizenship Groups` == "Total") %>%
  select(TIME_PERIOD, `Migration Type`, OBS_VALUE) %>%
  pivot_wider(names_from = `Migration Type`, values_from = OBS_VALUE) %>%
  mutate(Date = floor_date(yq(TIME_PERIOD), "quarter"), # Forces to 1st of quarter
         Net_Migration = `Migrant arrivals` - `Migrant departures`,
         SA_Demand = (Net_Migration * 0.075) / 2.5) %>%
  filter(Date >= "2016-01-01")

# --- Clean Supply Data ---
supply_clean <- supply_raw %>%
  rename(Date = 1) %>%
  mutate(Date = floor_date(as.Date(Date), "quarter"), # Forces to 1st of quarter
         Completions = as.numeric(`A83802017C`)) %>%
  filter(!is.na(Completions), Date >= "2016-01-01")

# --- Merge ---
# Check row count after merge: if 0, dates still don't match
combined_df <- mig_clean %>%
  inner_join(price_clean, by = "Date") %>%
  inner_join(supply_clean, by = "Date")

# DEBUG: Print this to your console to check if the merge worked
print(paste("Number of rows in combined data:", nrow(combined_df)))

# =========================================================
# 4. THE 4 GRAPHICS (Fixed aesthetics)
# =========================================================

# GRAPHIC 1: Adelaide Price Trend (Already working)
plot1 <- ggplot(price_clean, aes(x = Date, y = Price)) +
  geom_line(color = "darkred", linewidth = 1) +
  labs(title = "1. Adelaide Median House Price Trend", y = "Price ($'000)", x = "") +
  theme_minimal()

# GRAPHIC 2: The Paradox (Growth vs Migration)
# Added 'na.rm = TRUE' to prevent plotting errors
plot2 <- ggplot(combined_df) +
  annotate("rect", xmin = as.Date("2020-03-01"), xmax = as.Date("2021-12-01"), 
           ymin = -Inf, ymax = Inf, alpha = 0.1, fill = "grey") +
  geom_col(aes(x = Date, y = Net_Migration/20000, fill = "Net Migration (Scaled)"), alpha = 0.4) +
  geom_line(aes(x = Date, y = Price_Growth, color = "Quarterly Price Growth %"), linewidth = 1) +
  scale_color_manual(values = c("Quarterly Price Growth %" = "darkpurple")) +
  scale_fill_manual(values = c("Net Migration (Scaled)" = "steelblue")) +
  labs(title = "2. The Housing Migration Paradox",
       subtitle = "Growth spikes during zero migration (shaded)",
       y = "Index Value", x = "", fill = "", color = "") +
  theme_minimal() + theme(legend.position = "bottom")

# GRAPHIC 3: Physical Supply-Demand Gap
plot3 <- ggplot(combined_df) +
  geom_area(aes(x = Date, y = SA_Demand, fill = "Migrant Demand"), alpha = 0.2) +
  geom_line(aes(x = Date, y = Completions, color = "SA Supply"), linewidth = 1) +
  scale_fill_manual(values = c("Migrant Demand" = "steelblue")) +
  scale_color_manual(values = c("SA Supply" = "darkorange")) +
  labs(title = "3. SA Housing Supply vs. Demand", y = "Houses", x = "", fill = "", color = "") +
  theme_minimal() + theme(legend.position = "bottom")

# GRAPHIC 4: Correlation Analysis
plot4 <- ggplot(combined_df, aes(x = Net_Migration, y = Price_Growth)) +
  geom_point(alpha = 0.5, color = "purple") +
  geom_smooth(method = "lm", color = "black", linetype = "dashed", se = FALSE) +
  labs(title = "4. Migration vs. Price Growth",
       x = "Net Migration (National)", y = "Price Growth %") +
  theme_minimal()

# Display All Together
grid.arrange(plot1, plot2, plot3, plot4, ncol = 2)