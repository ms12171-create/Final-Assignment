library(tidyverse)
library(sf)
library(janitor)
library(lubridate)

# 1. Read & Filter Street Trees 
trees_2020_2024 <- read_csv("data/Forestry_Planting_Spaces_20261202.csv") %>%
  clean_names() %>%
  mutate(
    created_dt = mdy_hms(created_date),
    updated_dt = mdy_hms(updated_date)
  ) %>%
  filter(
    !is.na(geometry),
    is.na(created_dt) | year(created_dt) <= 2024,
    ps_site == "Street",
    ps_status == "Populated" | year(updated_dt) > 2024
  ) %>%
  select(objectid, borough, ps_site, ps_status, created_dt, updated_dt, geometry)

# 2. Convert to Spatial Features & Reproject to NYC CRS
trees_sf <- trees_2020_2024 %>%
  st_as_sf(wkt = "geometry", crs = 4326) %>%
  st_transform(2263)

# 3. Export Clean Spatial Layer
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
st_write(trees_sf, "data/processed/nyc_active_trees_2020_2024.gpkg", delete_dsn = TRUE)