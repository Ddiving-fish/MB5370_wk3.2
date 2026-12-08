#library
library(tidyverse)
library(readxl)

#Housekeeping
rm(list = ls())
metadata <- read_excel("data/charter-fishing-annual-species.xlsx")
#There are 2 different year type "calendar" and "financial", we shall use only calendar
metadata %>%
  count(YearType)

#target specie is barramundi, total 104 records
metadata %>%
  count(SpeciesCommonName)

#pick out barramundi data
barramundi_data <- metadata %>%
  #we only need calendar year and Barramundi
  filter(
    YearType == "Calendar",
    SpeciesCommonName == "Barramundi"
  ) %>%
  #pick out time(year), regions, kg and No for calculate mean bodymass
  select(
    Year,
    SpeciesCommonName,
    Region,
    Catch_Kg,
    Catch_No
  )
#calculate mean weight
barramundi_data <- barramundi_data %>%
  mutate(
    Mean_weight = Catch_Kg / Catch_No
  )
#draw the polt
#basic code for draw the polt
plotfish <- ggplot(barramundi_data,
                aes(x = Year,
                    y = Mean_weight,
                    colour = Region)) +
  geom_line(aes(linetype = Region), linewidth = 0.8) +
  #make 'QLD' dash line because QLD is a combine of 2 regions
  scale_linetype_manual(
    values = c("QLD" = "dashed",
               "GOC" = "solid",
               "East Coast" = "solid",
               "Unspecified" = "solid"),
    guide = "none"
  ) +
  geom_point(size = 2) +
  labs(
    title = "Annual changes in mean weight of Barramundi",
    x = "Year",
    y = "Mean individual weight (kg)",
    colour = "Region"
  ) +
  #seprate x bar, from 2007 to 2025, seprate by 2 years
  scale_x_continuous(breaks = seq(2007, 2025, 2)) +
  theme_bw() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.title = element_text(size = 12),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

plotfish
