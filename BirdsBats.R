#Loading sampling events csv
events_BirdsBats <- read_csv("data/BirdsBats/events_BirdsBats.csv",
                             show_col_types = FALSE) %>%
  select(eventID, samplingProtocol, locality) %>%
  filter(str_starts(eventID, "NS") | str_starts(eventID, "SS"))

# loading associated occurences, removing NAs
occ_BirdsBats <- read_csv("data/BirdsBats/occ_BirdsBats.csv",
                          show_col_types = FALSE,
                          col_types = cols(.default = col_character()),
                          na = c("", "NA", "N/A")) %>%
  select(eventID, scientificName, individualCount,
         occurrenceStatus, class) %>%
  filter(occurrenceStatus == "1",
         !is.na(scientificName),
         !is.na(individualCount),
         class %in% c("Aves", "Mammalia")) %>%
  mutate(individualCount = as.numeric(individualCount)) %>%
  filter(!is.na(individualCount))

# Combining occurrences with sampling events
comb_BirdsBats <- occ_BirdsBats %>%
  left_join(events_BirdsBats, by = "eventID") %>%
  mutate(Hillside = case_when(
    str_starts(eventID, "NS") ~ "North hillside",
    str_starts(eventID, "SS") ~ "South hillside"
  )) %>%
  filter(!is.na(Hillside))



# isolating birds to plot
abundance_birds <- comb_BirdsBats %>%
  filter(class == "Aves") %>%
  count(scientificName, Hillside,
        wt = individualCount, name = "Abundance") %>%
  complete(scientificName, Hillside, fill = list(Abundance = 0)) %>%
  group_by(scientificName) %>%
  mutate(Total = sum(Abundance)) %>%
  ungroup() %>%
  # Only including bird taxa with at least 8 combined records
  filter(Total >= 8)

# Plotting bird occurence levels between hillsides
ggplot(abundance_birds,
       aes(x = reorder(scientificName, Total),
           y = Abundance,
           fill = Hillside)) +
  geom_col(position = position_dodge(width = 0.8),
           width = 0.7) +
  geom_text(aes(label = Abundance),
            position = position_dodge(width = 0.8),
            hjust = -0.3, size = 3) +
  coord_flip() +
  scale_fill_manual(values = c("North hillside" = "red",
                               "South hillside" = "blue")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = NULL, y = "Combined bird counts",
       fill = NULL) +
  theme_bw(base_size = 12) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text.y = element_text(size = 9),
        legend.position = "top")




# isolating bats to plot
abundance_bats <- comb_BirdsBats %>%
  filter(class == "Mammalia") %>%
  count(scientificName, Hillside,
        wt = individualCount, name = "Abundance") %>%
  complete(scientificName, Hillside, fill = list(Abundance = 0)) %>%
  group_by(scientificName) %>%
  mutate(Total = sum(Abundance)) %>%
  ungroup() %>%
  # Only including bat taxa with at least 3 combined records
  filter(Total >= 3)

# Plotting bat presence/absence between hillsides
ggplot(abundance_bats,
       aes(x = reorder(scientificName, Total),
           y = Abundance,
           fill = Hillside)) +
  geom_col(position = position_dodge(width = 0.8),
           width = 0.7) +
  geom_text(aes(label = Abundance),
            position = position_dodge(width = 0.8),
            hjust = -0.3, size = 3) +
  coord_flip() +
  scale_fill_manual(values = c("North hillside" = "red",
                               "South hillside" = "blue")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = NULL, y = "Number of bat occurences",
       fill = NULL) +
  theme_bw(base_size = 12) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        legend.position = "top")
