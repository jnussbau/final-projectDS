
library(tidyverse)
library(terra)
library(sf)

# State+County shapefiles
us_states <- st_read("data/raw/cb_2018_us_county_5m/cb_2018_us_county_5m.shp")

lower_48 <- us_states |> 
  left_join(tigris::states() |> st_drop_geometry() |> dplyr::select(GEOID, state = NAME),
            by = join_by(STATEFP == GEOID)) |> 
  filter(STATEFP != "15"& STATEFP != "11" & STATEFP != "02" & STATEFP != "72"
         & STATEFP != "78" & STATEFP != "60" & STATEFP != "66" & STATEFP != "69"
         & GEOID != "53055" & GEOID != "25019") |>
  st_transform(5070)
  

st_write(lower_48, "data/clean/lower_48/lower_48.shp", delete_dsn = T)


# Damages
damages <- lower_48 |> 
  mutate(full = str_c(NAME, ", ", state)) |>
  dplyr::select(full) |> 
  left_join(read_csv("data/raw/swine-management.csv") |> 
              mutate(county = str_remove(`County Name`, " County"),
                     county = str_remove(county, " Parish"),
                     full = str_c(county, ", ", State)), 
            by = join_by(full)) |> 
  filter(!is.na(county)) |> 
  mutate(before = as.numeric(str_remove(`Percent of crops damaged before`, "%")),
         after = as.numeric(str_remove(`Percent of crops damaged after`, "%"))) |> 
  dplyr::select(county, state = State, prev_yr_damages = `State Previous Damages per year`,
                before, after, traps = Traps, aerial = `Aerial Removal`, shooting = Shooting,
                cost = `Project Cost`)

st_write(damages, "data/clean/swine_management/swine_management.shp", delete_dsn = T)


# USDA Swine Data
clean_counties <- function(year) {
  read_csv(str_c("data/raw/swine-counties/counties_", year, ".csv"), show_col_types = F) |> 
    dplyr::select(county_ID = FIPS,
                  county = NAME,
                  state = STATE_NAME) |> 
    mutate(swine = TRUE, year = year) |> 
    unique()
}

combined_counties <- list_rbind(map(2020:2025, clean_counties)) |> 
  pivot_wider(names_from = year, values_from = swine,
              names_prefix = "swine_") |> 
  mutate(across(where(is.logical), ~if_else(is.na(.x), FALSE, .x)))

combined_counties <- lower_48 |> 
  left_join(combined_counties)

combined_counties_long <- combined_counties |> 
  pivot_longer(cols = c(swine_2020,swine_2021,swine_2022,swine_2023,swine_2024, swine_2025), names_to = "year", values_to = "swine") |>
  mutate(year = as.numeric(str_remove(year, "swine_")),
         county_ID = as.character(county_ID)) |> 
  mutate(county_ID = if_else(str_length(county_ID) == 4, str_c("0", county_ID), county_ID)) 

st_write(combined_counties, "data/clean/combined_counties/combined_counties.shp", delete_dsn = T)
st_write(combined_counties_long, "data/clean/combined_counties/combined_counties_long.shp", delete_dsn = T)


# County Climate Data
read_climate <- function(variable) {
  read_csv(str_c("data/raw/", variable, ".csv"), show_col_types = F) |>
    mutate(county = str_remove(Name, "County"),
           state = State,
           ID3 = str_sub(ID, -3, -1)) |> 
    select(ID, ID3, county, state, all_of(variable))
}

states <- tigris::states() |> st_drop_geometry() |> select(GEOID, name = NAME)

climate <- read_climate("temp2125") |> 
  left_join(read_climate("dailymin2125")) |> 
  left_join(read_climate("dailymax2125")) |> 
  left_join(read_climate("precip2125")) |> 
  left_join(states, by = join_by(state == name)) |> 
  mutate(GEOID = str_c(GEOID, ID3)) |> 
  select(GEOID, where(is.numeric))

write_csv(climate, "data/clean/climate_county.csv")

# Agriculture data
read_crops <- function(crop) {
  read_csv(str_c("data/raw/", crop, ".csv"), show_col_types = F) |> 
    filter(Period == "YEAR", County != "OTHER COUNTIES") |> 
    select(year = Year, state = State, county = County,
           stateID = `State ANSI`, countyID = `County ANSI`,
           `Data Item`, Value) |> 
    pivot_wider(names_from = `Data Item`, values_from = Value)
}

wheat <- read_crops("wheat") |> 
  select(year, state, county, stateID, countyID, contains("PRODUCTION")) |> 
  mutate(across(where(is.numeric), ~if_else(is.na(.x), 0, .x))) |> 
  mutate(wheat = `WHEAT, SPRING, DURUM - PRODUCTION, MEASURED IN BU` + 
           `WHEAT, WINTER - PRODUCTION, MEASURED IN BU` +
           `WHEAT, SPRING, (EXCL DURUM) - PRODUCTION, MEASURED IN BU`) |> 
  select(year, state, county, stateID, countyID, wheat) |> 
  mutate(wheat_cost = 4.90 * wheat) # Crop Values 2025 Summary 02/26/2026

soy <- read_crops("soybean") |> 
  select(year, state, county, stateID, countyID, soybean = `SOYBEANS - PRODUCTION, MEASURED IN BU`) |> 
  mutate(soy_cost = 10.20 * soybean) # Crop Values 2025 Summary 02/26/2026

corn <- read_crops("corn") |> 
  select(year, state, county, stateID, countyID, corn = `CORN, GRAIN - PRODUCTION, MEASURED IN BU`) |> 
  mutate(corn_cost = 4.10 * corn) #Crop Values 2025 Summary 02/26/2026

crop_production <- wheat |> 
  full_join(corn, by = join_by(year, state, county, stateID, countyID)) |> 
  full_join(soy, by = join_by(year, state, county, stateID, countyID)) |> 
  mutate(fullID = str_c(stateID, countyID)) |> 
  mutate(across(where(is.numeric), ~if_else(is.na(.x), 0, .x)))

write_csv(crop_production, "data/clean/crop_production.csv")


# Raster landcover data
raster <- rast("data/raw/Annual_NLCD_LndCov_2025_CU_C1V2/Annual_NLCD_LndCov_2025_CU_C1V2.tif")
vector <- tigris::counties()


reclass_matrix <- matrix(c(
  11, 1,
  12, 1,
  21, 2,
  22, 2,  
  23, 2,
  24, 2,
  41, 3,
  42, 3,
  43, 3,
  81, 4,
  82, 4,
  90, 5,
  95, 5,
  31, 6,
  52, 7,
  71, 7
), ncol = 2, byrow = TRUE)

raster <- classify(raster, reclass_matrix)

vector <- st_transform(vector, crs(raster))

crop_raster <- crop(raster, vector)
mask_raster <- mask(crop_raster, vector)


# Uncomment this to extract raster to vector
#vector$land_cover <- exactextractr::exact_extract(mask_raster, vector, 'majority') 

vector <- vector |> 
  mutate(land_cover = case_when(
    land_cover == 1 ~ "Water/Snow",
    land_cover == 2 ~ "Developed",
    land_cover == 3 ~ "Forest",
    land_cover == 4 ~ "Cropland",
    land_cover == 5 ~ "Wetlands",
    land_cover == 6 ~ "Barren",
    land_cover == 7 ~ "Shrub/Grassland"
  ))

vector <- vector |> 
  filter(STATEFP != "15"& STATEFP != "11" & STATEFP != "02" & STATEFP != "72"
         & STATEFP != "78" & STATEFP != "60" & STATEFP != "66" & STATEFP != "69")

st_write(vector |> dplyr::select(GEOID, land_cover), "data/clean/land_cover/land_cover.shp")

st_write(vector |> dplyr::select(GEOID, land_cover) |> left_join(combined_clean), "data/clean/land_swine/land_swine.shp")
