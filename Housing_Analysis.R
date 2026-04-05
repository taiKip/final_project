library(readxl)
library(tidyverse)
library(here)
library(lubridate)
library(gridExtra)

#Load Data
price_raw  <- read_excel(here("data", "643202.xlsx"), sheet = "Data1", skip = 9)
supply_raw <- read_excel(here("data", "87520038.xlsx"), sheet = "Data1", skip = 9)
mig_raw    <- read_csv(here("data", "ABS,OMAD_VISA,+..AUS.Q.csv"), show_col_types = FALSE)

#Clean Price Data
price_clean <- price_raw %>%
  rename(Date = 1) %>%
  mutate(Date = floor_date(as.Date(Date), "quarter"), 
         Price = as.numeric(`A83728557A`)) %>%
  filter(!is.na(Price), Date >= "2016-01-01") %>%
  arrange(Date) %>% 
  mutate(Price_Growth = (Price - lag(Price)) / lag(Price) * 100)

#Clean Migration Data
mig_clean <- mig_raw %>%
  filter(`Visa and Citizenship Groups` == "Total") %>%
  select(TIME_PERIOD, `Migration Type`, OBS_VALUE) %>%
  pivot_wider(names_from = `Migration Type`, values_from = OBS_VALUE) %>%
  mutate(Date = floor_date(yq(TIME_PERIOD), "quarter"), 
         Net_Migration = `Migrant arrivals` - `Migrant departures`,
         SA_Demand = (Net_Migration * 0.075) / 2.5) %>%
  filter(Date >= "2016-01-01")

# Clean Supply Data
supply_clean <- supply_raw %>%
  rename(Date = 1) %>%
  mutate(Date = floor_date(as.Date(Date), "quarter"), 
         Completions = as.numeric(`A83802017C`)) %>%
  filter(!is.na(Completions), Date >= "2016-01-01")

#Merge Data
combined_df <- mig_clean %>%
  inner_join(price_clean, by = "Date") %>%
  inner_join(supply_clean, by = "Date")

# Generate Descriptive Statistics
stats_table <- combined_df %>%
  select(Price, Price_Growth, Net_Migration, Completions) %>%
  pivot_longer(cols = everything(), names_to = "Variable", values_to = "Value") %>%
  group_by(Variable) %>%
  summarise(
    Mean = mean(Value, na.rm = TRUE),
    Median = median(Value, na.rm = TRUE),
    Min = min(Value, na.rm = TRUE),
    Max = max(Value, na.rm = TRUE),
    Std_Dev = sd(Value, na.rm = TRUE)
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

View(stats_table)

#Plots

# Graph 1
plot1 <- ggplot(price_clean, aes(x = Date, y = Price)) +
  geom_line(color = "darkred", linewidth = 1) +
  labs(title = "1. Adelaide Median House Price Trend", y = "Price ($'000)", x = "") +
  theme_minimal()

# Graph 2
# Graph 2 Improved
plot2 <- ggplot(combined_df) +
  # 1. Background Annotation (The "Paradox" window)
  annotate("rect", xmin = as.Date("2020-03-01"), xmax = as.Date("2021-12-01"), 
           ymin = -Inf, ymax = Inf, alpha = 0.1, fill = "red") +
  
  # 2. Migration Columns (Scaled to fit the 0-10% range of price growth)
  # Assuming Net_Migration max is ~200,000, dividing by 20,000 puts it at 10.
  geom_col(aes(x = Date, y = Net_Migration / 20000, fill = "Net Migration"), 
           alpha = 0.5) +
  
  # 3. Price Growth Line
  geom_line(aes(x = Date, y = Price_Growth, color = "Quarterly Price Growth %"), 
            linewidth = 1.2) +
  
  # 4. Dual Axis Scaling
  # This makes the right side of the graph show the actual Migration numbers
  scale_y_continuous(
    name = "Price Growth (%)",
    sec.axis = sec_axis(~ . * 20000, name = "Net Migration (Persons)")
  ) +
  
  # 5. Styling and Labels
  scale_color_manual(values = c("Quarterly Price Growth %" = "darkred")) +
  scale_fill_manual(values = c("Net Migration" = "steelblue")) +
  labs(
    title = "2. The Housing Migration Paradox",
    subtitle = "Prices surged while borders were closed (red shading)",
    x = NULL,
    fill = NULL, 
    color = NULL
  ) +
  theme_minimal() + 
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 14)
  )
# Graph 3
plot3 <- ggplot(combined_df) +
  geom_area(aes(x = Date, y = SA_Demand, fill = "Migrant Demand"), alpha = 0.2) +
  geom_line(aes(x = Date, y = Completions, color = "SA Supply"), linewidth = 1) +
  scale_fill_manual(values = c("Migrant Demand" = "steelblue")) +
  scale_color_manual(values = c("SA Supply" = "darkorange")) +
  labs(title = "3. SA Housing Supply vs. Demand", y = "Houses", x = "", fill = "", color = "") +
  theme_minimal() + theme(legend.position = "bottom")

# Graph 4
plot4 <- ggplot(combined_df, aes(x = Net_Migration, y = Price_Growth)) +
  geom_point(alpha = 0.5, color = "purple") +
  geom_smooth(method = "lm", color = "black", linetype = "dashed", se = FALSE) +
  labs(title = "4. Migration vs. Price Growth",
       x = "Net Migration (National)", y = "Price Growth %") +
  theme_minimal()

#Final Display
plot2
#grid.arrange(plot1, plot2, plot3, plot4, ncol = 2)
