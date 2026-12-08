library(readxl)
library(tidyverse)

setwd("C:/Local Files/Fall 2026/Stat 410/Group Project")
data <- read_excel("sfu_burnaby_rooms.xlsx")



#remove: south east classroom block, courtyard residence,
#burnaby mountain district energy utility, discover 1/2,
#facility services, first peoples gathing house,
#gibson art museum, haplern centre, shell house residence,
#residence phase 1 east/west building, 

length(unique(data$`Building Name`))
building_list <- unique(data$`Building Name`)

#unwanted <- c(4,11,15,17,18,19,20,21,22,23,24,25,26,27,29,34,35,37,38,39,40,41) #index of unwanted buildings
#wanted <- setdiff(seq.int(1,length(building_list)),unwanted)

data_clean <- data %>%
  mutate(Strata = case_when(
    `Building Name` == "West Mall Centre" ~ "West",
    `Building Name` %in% building_list[c(5,16,19)] ~ "Central",
    `Building Name` %in% building_list[c(1,17,18)] ~ "AQ",
    `Building Name` %in% building_list[c(6,4)] ~ "North",
    `Building Name` %in% building_list[c(8,11,14,13)] ~ "Shrum",
    `Building Name` %in% building_list[c(3,7,15)] ~ "North-East",
    `Building Name` %in% building_list[c(2,9,12)] ~ "South-East"
    ))

N <- nrow(data_clean)
Nh <- data_clean %>% count(Strata)
n <- 50
wh <- Nh$n / N
wh

prop_nh <- n * wh
prop_nh

practical_prop_nh <- data.frame(Strata = Nh$Strata,
                                n_h = round(prop_nh))
practical_prop_nh

set.seed(119)

prop_alloc <- data_clean %>%
  left_join(practical_prop_nh, by = "Strata") %>%
  group_by(Strata) %>%
  filter(row_number() %in% sample(n(), first(n_h))) %>%
  ungroup() %>%
  select(-n_h)
view(prop_alloc)

write_csv(prop_alloc, "sampled_rooms_propalloc.csv")

strata_summary <- data_clean %>%
  distinct(Strata, `Building Name`) %>%
  group_by(Strata) %>%
  summarise(
    Buildings = paste(sort(`Building Name`), collapse = ", "),
    .groups = "drop"
  )

print(strata_summary)
knitr::kable(strata_summary
             )
