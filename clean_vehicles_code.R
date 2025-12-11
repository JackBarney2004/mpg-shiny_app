## Jack Barney 
## Final Project code cleaning

library(tidyverse)
# Import Data
mpg_vehicles <- read_csv("vehicles.csv")

# Select Columns
mpg_clean <- mpg_vehicles %>% 
  select(barrels08, city08, co2TailpipeGpm, comb08,
         cylinders, engId, fuelCost08, fuelType, highway08,
         id, make, model, trany, VClass, year, youSaveSpend
         ) %>% 
  rename("barrels" = barrels08,
         "city_mpg" = city08,
         "co2_emissions" = co2TailpipeGpm,
         "combo_mpg" = comb08,
         "fuel_cost" = fuelCost08,
         "fuel_type" = fuelType,
         "highway_mpg" = highway08,
         "vehicle_class" = VClass,
         "save_spend" = youSaveSpend) %>% 
  mutate(across(c(cylinders, engId, id), as.factor)) %>% 
  filter(fuel_type %in% c("Regular", "Diesel", "Premium", "CNG",
                         "Gasoline or natural gas",
                         "Gasoline or E85", "Gasoline or propane",
                         "Premium or E85", "Midgrade"
                         ),
         barrels >= 3) %>% 
  drop_na(cylinders)

write.csv(mpg_clean, "mpg_clean.csv", row.names = F)
