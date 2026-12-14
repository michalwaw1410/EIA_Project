library(tidyverse)

#loading sampling events and removing Nas from analysis
events_mammals <- read_csv("data/Mammals/events_mammals.csv",
                           show_col_types = FALSE) %>%
  select(eventID, samplingProtocol, CameraID, eventDate) %>%
  filter(!is.na(eventID))

# Rloading asociated occurences
occ_mammals <- read_csv("data/Mammals/occ_mammals.csv",
                        show_col_types = FALSE) %>%
  select(eventID, ScientificName, QuantityIndividuals, ImageID) %>%
  filter(!is.na(ScientificName)) %>%
  rename(scientificName = ScientificName,
         individualCount = QuantityIndividuals) %>%
  mutate(scientificName = str_trim(scientificName))

# Combining datasets
comb_mammals <- events_mammals %>%
  left_join(occ_mammals, by = "eventID") %>%
  mutate(Hillside = case_when(
    str_starts(eventID, "NS") ~ "North hillside",
    str_starts(eventID, "SS") ~ "South hillside"
  )) %>%
  filter(!is.na(Hillside))

# Calculating sum of sampling events per hillside.
total_events <- comb_mammals %>%
  distinct(eventID, Hillside) %>%
  count(Hillside, name = "TotalEvents")

# Calculating percentage frequency of occurrence
occurrence_mammals <- comb_mammals %>%
  filter(!is.na(scientificName)) %>%
  distinct(eventID, scientificName, Hillside) %>%
  count(scientificName, Hillside, name = "Detections") %>%
  complete(scientificName, Hillside, fill = list(Detections = 0)) %>%
  left_join(total_events, by = "Hillside") %>%
  mutate(Occurrence = (Detections / TotalEvents) * 100)

# Plotting mammal occurrence between hillsides
ggplot(occurrence_mammals,
       aes(x = reorder(scientificName, Occurrence),
           y = Occurrence,
           fill = Hillside)) +
  geom_col(position = position_dodge(width = 0.8),
           width = 0.7) +
  geom_text(aes(label = round(Occurrence, 1)),
            position = position_dodge(width = 0.8),
            hjust = -0.3, size = 3.5) +
  coord_flip() +
  scale_fill_manual(values = c("North hillside" = "red",
                               "South hillside" = "blue")) +
  scale_y_continuous(limits = c(0, 100),
                     breaks = seq(0, 100, 20)) +
  labs(x = NULL, y = "Frequency of occurrence (%)",
       fill = NULL) +
  theme_bw(base_size = 12) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        legend.position = "top")