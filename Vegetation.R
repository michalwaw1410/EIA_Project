

library(tidyverse)
library(sf)
# Imported CSV files
# column names were standardasied between north and south hillside surveyors
read_veg <- function(file) {
  read_csv(
    file,
    na = c("", "NA", "?"),
    col_types = cols(.default = col_character()),
    name_repair = function(x) make.names(x, unique = TRUE)
  )
}

events <- read_veg("data/Vegetation/events_veg.csv")

north <- read_veg("data/Vegetation/occ_north_veg.csv")

south <- read_veg("data/Vegetation/occ_south_veg.csv")


# Remove duplicate and empty columns
south <- south %>%
  select(-any_of(c(
    "eventID.1",
    "Habitat.type.1",
    "decimalLatitude.1",
    "decimalLongitude.1",
    "X"
  ))) %>%
  rename(what3words = What3Words)

# Identify the hillslope of each observation
north <- north %>%
  mutate(Slope = "North")

south <- south %>%
  mutate(Slope = "South")

# Combine both datasets
vegetation <- bind_rows(north, south) %>%
  mutate(
    decimalLatitude = as.numeric(decimalLatitude),
    decimalLongitude = as.numeric(decimalLongitude)
  )
# Select useful event information
events_clean <- events %>%
  select(
    eventID,
    Timing,
    Weather,
    samplingProtocol,
    samplingEffort,
    sampleSizeValue,
    sampleSizeUnit,
    locationID
  )

# Join vegetation observations with sampling events
vegetation <- vegetation %>%
  mutate(joinID = str_remove(eventID, "R$")) %>%
  left_join(
    events_clean,
    by = c("joinID" = "eventID")
  )


# Keep observations with coordinates
vegetation_clean <- vegetation %>%
  drop_na(decimalLongitude, decimalLatitude)

# Convert to spatial points
vegetation_sf <- st_as_sf(
  vegetation_clean,
  coords = c("decimalLongitude", "decimalLatitude"),
  crs = 4326,
  remove = FALSE
)



#saving data on vegetation on both slopes as separate vector layers in a geopackage

vegetation_sf %>%
  filter(Slope == "North") %>%
  st_write(
    "vegetation.gpkg",
    layer = "North_Vegetation",
    delete_layer = TRUE
  )

vegetation_sf %>%
  filter(Slope == "South") %>%
  st_write(
    "vegetation.gpkg",
    layer = "South_Vegetation",
    delete_layer = TRUE
  )

