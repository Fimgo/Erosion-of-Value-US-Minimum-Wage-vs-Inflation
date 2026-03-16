# --- 1. Load Libraries ---
library(fredr)
library(dplyr)
library(ggplot2)

# --- 2. Configuration ---
fredr_set_key("9428ae990e74e9577da4e7990a087c90") 

# --- 3. Get Data ---
# Federal Minimum Wage
min_wage <- fredr(series_id = "FEDMINNFRWG", observation_start = as.Date("1970-01-01"))

# Consumer Price Index (CPI) - Inflation
cpi <- fredr(series_id = "CPIAUCSL", observation_start = as.Date("1970-01-01"))

# --- 4. Data Processing ---
# We need to adjust the wage for inflation
# Formula: Real Wage = (Nominal Wage / CPI) * Current CPI
current_cpi <- tail(cpi$value, 1)

analysis_data <- min_wage %>%
  inner_join(cpi, by = "date", suffix = c("_wage", "_cpi")) %>%
  mutate(real_wage = (value_wage / value_cpi) * current_cpi)

# --- 5. Visualization ---
ggplot(analysis_data, aes(x = date)) +
  # Nominal Wage (The law)
  geom_line(aes(y = value_wage, color = "Nominal Minimum Wage"), linewidth = 1) +
  # Real Wage (Buying power in today's dollars)
  geom_line(aes(y = real_wage, color = "Inflation-Adjusted Wage (2024 Dollars)"), linewidth = 1.2) +
  scale_color_manual(values = c("Nominal Minimum Wage" = "blue", 
                                "Inflation-Adjusted Wage (2024 Dollars)" = "red")) +
  labs(
    title = "Erosion of Purchasing Power: US Minimum Wage",
    subtitle = "Comparing statutory wage vs. real value adjusted for inflation (CPI)",
    x = "Year",
    y = "Hourly Wage ($)",
    color = "Legend",
    caption = "Source: FRED (FEDMINNFRWG & CPIAUCSL)"
  ) +
  theme_minimal()

# --- 6. Save Plot ---
ggsave("min_wage_inflation_analysis.png", width = 10, height = 6)