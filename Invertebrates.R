library(tidyverse)



#
events_inv <- read_csv("data/Invertebrates/events_inv.csv", 
                       show_col_types = FALSE) %>%
  select(eventID, samplingProtocol, locationID) %>%
  mutate(samplingProtocol = str_trim(samplingProtocol)) %>%
  filter(!is.na(eventID))


occ_inv <- read_csv("data/Invertebrates/occ_inv.csv", 
                    show_col_types = FALSE,
                    col_types = cols(.default = col_character())) %>%
  select(eventID, kingdom, scientificName, organismQuantity,
         occurrenceStatus) %>%
  # Filling in missing eventIDs
  fill(eventID) %>%
  filter(str_to_lower(kingdom) == "animalia",
         occurrenceStatus == "present") %>%
  mutate(individualCount = as.numeric(organismQuantity))

# Combining occurrences with sampling events
comb_inv <- occ_inv %>%
  left_join(events_inv, by = "eventID") %>%
  mutate(eventMatched = !is.na(samplingProtocol),
         Site = eventID)



# Plotting abundance of taxa with at least 8 invdividuals recorded across both hillsides

# splitting data into the two hillsides
comb_inv <- comb_inv %>%
  mutate(Hillside = case_when(
    str_starts(eventID, "NS") ~ "North hillside",
    str_starts(eventID, "SS") ~ "South hillside"
  ))

# Sfiltering so only taxa with above 8 individuals recorded show
selected_taxa <- comb_inv %>%
  filter(!is.na(scientificName), !is.na(Hillside)) %>%
  count(scientificName, wt = individualCount, name = "Total") %>%
  filter(Total >= 8)

# Calculating abundance 
abundance_inv <- comb_inv %>%
  filter(scientificName %in% selected_taxa$scientificName,
         !is.na(Hillside)) %>%
  count(scientificName, Hillside,
        wt = individualCount, name = "Abundance") %>%
 
  complete(scientificName, Hillside, fill = list(Abundance = 0)) %>%
  left_join(selected_taxa, by = "scientificName")

# Plotting abundance of taxa of north and south hillsides
ggplot(abundance_inv,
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
  labs(x = NULL, y = "Number of individuals", fill = NULL) +
  theme_bw(base_size = 12) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        legend.position = "top")
