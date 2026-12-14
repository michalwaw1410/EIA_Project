

library(tidyverse)
library(sf)

# column names were standardasied between north and south hillside surveyors
read_veg <- function(file) {
  read_csv(
    file,
    na = c("", "NA", "?"),
    col_types = cols(.default = col_character()),
    name_repair = function(x) make.names(x, unique = TRUE)
  )
}
# Imported CSV files
events <- read_veg("data/Vegetation/events_veg.csv")

north <- read_veg("data/Vegetation/occ_north_veg.csv")

south <- read_veg("data/Vegetation/occ_south_veg.csv")


# Duplicates and NA values were removed
south <- south %>%
  select(-any_of(c(
    "eventID.1",
    "Habitat.type.1",
    "decimalLatitude.1",
    "decimalLongitude.1",
    "X"
  ))) %>%
  rename(what3words = What3Words)

# Identified the hillside of each observation
north <- north %>%
  mutate(Slope = "North")

south <- south %>%
  mutate(Slope = "South")

# Combined both datasets
vegetation <- bind_rows(north, south) %>%
  mutate(
    decimalLatitude = as.numeric(decimalLatitude),
    decimalLongitude = as.numeric(decimalLongitude)
  )
# Selected which columns to save as a vector layer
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

# Connecetd  associated occurences from both sites with sampling event data
vegetation <- vegetation %>%
  mutate(joinID = str_remove(eventID, "R$")) %>%
  left_join(
    events_clean,
    by = c("joinID" = "eventID")
  )


# Discarded data without assigned coordinates
vegetation_clean <- vegetation %>%
  drop_na(decimalLongitude, decimalLatitude)

# Converted to coordinates to points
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

