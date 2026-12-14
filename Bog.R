library(tidyverse)


#this R code plots abundance of each taxon from invertebrate bog and stream survey.

library(tidyverse)

#reading the file and removing phase I part of the data as I'm interested in abundance of invertebrates
events_bog <- read_csv("data/Bog/events_bog.csv", show_col_types = FALSE) %>%
  select(eventID, samplingProtocol, locationID) %>%
  mutate(samplingProtocol = str_trim(samplingProtocol)) %>%
  filter(samplingProtocol %in% c("Pond Dipping", "Kick Sampling"))

occ_bog <- read_csv("data/Bog/occ_bog.csv", show_col_types = FALSE,
                col_types = cols(.default = col_character())) %>%
  select(eventID, kingdom, scientificName, individualCount, occurrenceStatus) %>%
  #filling in missing eventIDs
  fill(eventID) %>%
  filter(kingdom == "Animalia", occurrenceStatus == "present") %>%
  mutate(individualCount = as.numeric(individualCount))
#combining occurences with sampling event
comb_bog <- events_bog %>%
  left_join(occ_bog, by = "eventID") %>%
  mutate(individualCount = replace_na(individualCount, 0),
         Site = str_remove(eventID, "INV-"))


comb_bog %>%
  filter(!is.na(scientificName)) %>%
  count(scientificName, wt = individualCount, name = "Abundance") %>%
  ggplot(aes(x = reorder(scientificName, Abundance), y = Abundance)) +
  geom_col(fill = "grey", width = 0.7) +
  geom_text(aes(label = Abundance), hjust = -0.4) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = NULL, y = "Number of individuals") +
  theme_bw(base_size = 12) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank())
