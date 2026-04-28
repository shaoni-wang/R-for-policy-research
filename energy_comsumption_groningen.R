# Load required packages
library(tidyverse)
library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)

# Read the CSV file (adjust path as needed)
raw_data <- read.csv("/Users/wangshaoni/Desktop/R-demo/energy_consumption_groningen.csv",  
                     sep = ";", 
                     dec = ",",  # Dutch uses comma as decimal
                     header = TRUE,
                     stringsAsFactors = FALSE)

# Clean column names
colnames(raw_data) <- c("Home_Features", "Region", "Year", 
                        "Avg_Gas_m3", "Avg_Electricity_kWh", 
                        "Avg_Net_Electricity_kWh", "District_Heating_Percent")

# Clean the data
energy_data <- raw_data %>%
  filter(Year %in% c("2020", "2021", "2022**", "2023**", "2024*")) %>%
  mutate(
    Year = case_when(
      Year == "2020" ~ 2020,
      Year == "2021" ~ 2021,
      Year == "2022**" ~ 2022,
      Year == "2023**" ~ 2023,
      Year == "2024*" ~ 2024,
      TRUE ~ NA_real_
    ),
    Avg_Gas_m3 = as.numeric(gsub(",", ".", Avg_Gas_m3)),
    Avg_Electricity_kWh = as.numeric(gsub(",", ".", Avg_Electricity_kWh)),
    Avg_Net_Electricity_kWh = as.numeric(gsub(",", ".", Avg_Net_Electricity_kWh)),
    District_Heating_Percent = as.numeric(gsub(",", ".", District_Heating_Percent))
  ) %>%
  filter(!is.na(Year))

# SUM DATA ACROSS HOME-FEATURES
energy_summed <- energy_data %>%
  group_by(Region, Year) %>%
  summarise(
    Total_Gas_m3 = sum(Avg_Gas_m3, na.rm = TRUE),
    Total_Electricity_kWh = sum(Avg_Electricity_kWh, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  filter(!(Total_Gas_m3 == 0 & Total_Electricity_kWh == 0))

# FILTER REGIONS WITH AT LEAST 3 YEARS OF DATA
# For Gas - find regions with 3+ years
gas_regions <- energy_summed %>%
  filter(!is.na(Total_Gas_m3), Total_Gas_m3 > 0) %>%
  group_by(Region) %>%
  summarise(years = n_distinct(Year)) %>%
  filter(years >= 3) %>%
  pull(Region)

# For Electricity - find regions with 3+ years  
electricity_regions <- energy_summed %>%
  filter(!is.na(Total_Electricity_kWh), Total_Electricity_kWh > 0) %>%
  group_by(Region) %>%
  summarise(years = n_distinct(Year)) %>%
  filter(years >= 3) %>%
  pull(Region)

# Keep only regions that have both gas AND electricity data
valid_regions <- intersect(gas_regions, electricity_regions)

# Filter the summed data to only valid regions
energy_filtered <- energy_summed %>%
  filter(Region %in% valid_regions)

# PREPARE DATA FOR ENERGY MIX PLOT, Convert gas to comparable units (kWh)
energy_long <- energy_filtered %>%
  select(Region, Year, Total_Gas_m3, Total_Electricity_kWh) %>%
  filter(!is.na(Total_Gas_m3) & !is.na(Total_Electricity_kWh)) %>%
  pivot_longer(cols = c(Total_Gas_m3, Total_Electricity_kWh),
               names_to = "Energy_Type",
               values_to = "Consumption") %>%
  mutate(
    Energy_Type = ifelse(Energy_Type == "Total_Gas_m3", 
                         "Natural Gas", 
                         "Electricity"),
    # Convert gas to kWh (1 m³ = 10 kWh)
    Consumption_kWh = ifelse(Energy_Type == "Natural Gas", 
                             Consumption * 10, 
                             Consumption)
  )

# ============================================
# PLOT 1: ENERGY TRANSITION - GAS VS ELECTRICITY
# ============================================
plot_energy_transition <- energy_long %>%
  ggplot(aes(x = Year, y = Consumption_kWh, color = Energy_Type)) +
  geom_line(size = 1.5) +
  geom_point(size = 3) +
  facet_wrap(~Region, scales = "free_y", ncol = 2) +
  labs(
    title = "Energy Transition in Groningen: Natural Gas vs Electricity",
    subtitle = "Gas converted to kWh (1 m³ = 9.10 kWh) for direct comparison",
    x = "Year",
    y = "Total Energy Consumption (kWh)",
    color = "Energy Source",
    caption = "Data source: CBS Statistics Netherlands"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 11, color = "gray40"),
    strip.text = element_text(face = "bold", size = 11),
    legend.position = "bottom",
    legend.title = element_text(face = "bold", size = 11),
    legend.text = element_text(size = 10),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 9)
  ) +
  scale_color_manual(values = c("Natural Gas" = "#E64B35", 
                                "Electricity" = "#4DBBD5")) +
  scale_x_continuous(breaks = c(2020, 2021, 2022, 2023, 2024))

# Display the plot
print(plot_energy_transition)

# ============================================
# PLOT 2: GAS REDUCTION PERCENTAGE
# ============================================
# Calculate percent reduction for each region
gas_reduction <- energy_filtered %>%
  group_by(Region) %>%
  arrange(Year) %>%
  summarise(
    Gas_First = first(Total_Gas_m3[Total_Gas_m3 > 0]),
    Gas_Last = last(Total_Gas_m3[Total_Gas_m3 > 0]),
    Reduction_Percent = round((Gas_First - Gas_Last) / Gas_First * 100, 1),
    First_Year = first(Year[Total_Gas_m3 > 0]),
    Last_Year = last(Year[Total_Gas_m3 > 0])
  ) %>%
  arrange(desc(Reduction_Percent))

plot_gas_reduction <- gas_reduction %>%
  ggplot(aes(x = reorder(Region, Reduction_Percent), 
             y = Reduction_Percent, 
             fill = Reduction_Percent)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(Reduction_Percent, "%")), 
            hjust = -0.2, 
            size = 4) +
  coord_flip() +
  scale_fill_gradient(low = "lightgreen", high = "darkgreen", guide = "none") +
  labs(
    title = "Natural Gas Reduction by Municipality",
    subtitle = paste("Percentage change from", min(gas_reduction$First_Year), 
                     "to", max(gas_reduction$Last_Year)),
    x = "",
    y = "Gas Consumption Reduction (%)",
    caption = "Higher percentages indicate faster clean energy transition"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 11, color = "gray40"),
    axis.title.x = element_text(size = 11),
    axis.text.y = element_text(size = 10, face = "bold"),
    panel.grid.minor = element_blank()
  ) +
  ylim(0, max(gas_reduction$Reduction_Percent) * 1.15)

print(plot_gas_reduction)


