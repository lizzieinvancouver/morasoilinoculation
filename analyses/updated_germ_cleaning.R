# Started November 6th, 2026
# Started by Jaslyne
# Taking raw .xslx data and cleaning it to add total germination %, t50 where 50% of seeds have germinated, and t50 where 50% of germinants have died.

# housekeeping
rm(list = ls())
options(stringsAsFactors = FALSE)

# libraries
library(ggplot2)
library(tidyverse)
library(readxl)
library(dplyr)

# set wd
user <- Sys.info()[["user"]]
setwd("/Users/jasly/Git/morasoilinoculation")


# loading in data

germ_raw <- read_csv("analyses/inputs/germination_data_messy.csv")

# getting rid of two rows with no data

germ_raw <- germ_raw[-c(211,212), ]



# first changing all germinant/death data to numerical from logical

lgl_cols <- sapply(germ_raw, is.logical)

germ_raw[lgl_cols] <- lapply(germ_raw[lgl_cols], as.numeric)

# now selecting all of the numeric columns, and applying is.na() <- 0

num_cols <- sapply(germ_raw, is.numeric)

germ_raw[num_cols] <- lapply(germ_raw[num_cols], function(x) {x[is.na(x)] <- 0; x})

germ_raw$total_germ <- germ_raw$"238_alive" + germ_raw$"238_dead" + germ_raw$"238_halfdead5"

germ_raw$total_germ_percent <- germ_raw$total_germ / 10 * 100


# changing the total germination percentages for pots with more than 10 seeds to 100, assume that all seeds germinated in this case.

germ_raw[18, "total_germ_percent"] <- 100
germ_raw[22, "total_germ_percent"] <- 100
germ_raw[24, "total_germ_percent"] <- 100
germ_raw[46, "total_germ_percent"] <- 100
germ_raw[141, "total_germ_percent"] <- 100
germ_raw[166, "total_germ_percent"] <- 100

# separating alive and dead germinant data

alive <- germ_raw[, !grepl("_dead", names(germ_raw))]

dead_raw <- germ_raw[, !grepl("alive", names(germ_raw))]

dead <- dead_raw[, !grepl("half", names(dead_raw))]

view(alive)
# box plot by with inoculation on x, total germination percentage on y

percent_germ_plot_by_inoculation <- ggplot(germ_raw, aes(x = as.factor(`inoculated_%`), y = `total_germ_percent`, color = as.factor(`inoculated_%`))) +
  geom_boxplot()+
  facet_grid(seed_species~soil_species)+
  labs(y = "Total Percentage of Seeds Germinated", x = "Percent Inoculated Soil")
  
percent_germ_plot_by_inoculation

ggsave(file = "./analyses/figures/percent_germ_by_treatment.pdf", plot = percent_germ_plot_by_inoculation, dpi = 800, units = "mm", width = 150, height = 100)



# Nov 8th

# sorting by seed species: TSHE and PSME

TSHE_alive <- filter(alive, seed_species == "TSHE")[, 6:67]
PSME_alive <- filter(alive, seed_species == "PSME")[, 6:67]

# Getting the total germination number per seed species

TSHE_total_germ <- sum(TSHE_alive$total_germ)

PSME_total_germ <- sum(PSME_alive$total_germ)

view(germ_raw)
germ_raw$`total_germ_%` <- NULL





# November 13th, 2026

# saving the new .csv file with the percent germinated column included

write.csv(germ_raw, "analyses/inputs/updated_germination_data_messy.csv", row.names = FALSE)
