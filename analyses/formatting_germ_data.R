# Started Nov 27th
# Started by Jaslyne Marek

# Working on list with vectors for morasoilinoculation data for Ken


# housekeeping
rm(list = ls())
options(stringsAsFactors = FALSE)

# setting working directory

user <- Sys.info()[["user"]]
setwd("/Users/jasly/Git/morasoilinoculation")

# Vectors to include

# Number of trays -> N_trays (15 per 0 & 10 inoculation, 5 for 25. 3 soil types, 2 seed species = (30 *6) + (5 *6) = 210)
# Number of seed species -> N_species (2)
# Number of soil types -> N_soil_types (3)
# Tray ID -> tray_ID (210 trays)
# Species ID for each tray (assign numbers to identifying information since Stand does not work with characters well) -> species_ID
# Soil type ID for each tray -> soil_ID
# Number of total seeds for each tray -> N_seeds_tray
# Number of unique observations (every combination of observation x tray) -> N_unique_observations
# Number of observations for each tray (sum of the entire vector should be equal to 8) -> N_observations_tray
# For each tray, starting (or lowest) index at which observations in 7. pertain to the tray specified in 4 -> 
# Amount of new germinants for each observation
# Amount of new deaths for each observation

germ_data <- read.csv("analyses/inputs/updated_germination_data.csv")
alive_long <- read.csv("analyses/inputs/alivelong.csv")
dead_long <- read.csv("analyses/inputs/deadlong.csv")

germ_data$tray_ID <- as.integer(interaction(
  germ_data$soil_species,
  germ_data$seed_species,
  germ_data$inoculated_.,
  germ_data$pot,
  drop = TRUE
))

alive_long$tray_ID <- as.integer(interaction(
  alive_long$soil_species,
  alive_long$seed_species,
  alive_long$inoculated,
  alive_long$pot,
  drop = TRUE
))

dead_long$tray_ID <- as.integer(interaction(
  dead_long$soil_species,
  dead_long$seed_species,
  dead_long$inoculated,
  dead_long$pot,
  drop = TRUE
))

germ_data <- germ_data[order(germ_data$tray_ID),]
alive_long <- alive_long[order(alive_long$tray_ID, alive_long$day_from_start),]
dead_long <- dead_long[order(dead_long$tray_ID, dead_long$day_from_start),]

N_trays <- 210
N_species <- 2
N_soil_types <- 3
tray_ID <- 1:210
species_ID <- ifelse(germ_data$seed_species == "PSME",1,2)
soil_ID <- ifelse(germ_data$soil_species == "PSME",1, 
                  ifelse(germ_data$soil_species == "THPL", 2, 3))
N_seeds_tray <- germ_data$total_seeds

observation_days <- length(unique(alive_long$day_from_start))
N_unique_obs <- observation_days*N_trays
N_obs_tray <- rep(observation_days, times = 210)
start_idx <- cumsum(N_obs_tray) - N_obs_tray + 1
N_new_germs <- integer(N_unique_obs)
N_new_deaths <- integer(N_unique_obs)


for (i in seq_len(N_trays)) {
  idx <- start_idx[i]:(start_idx[i] + N_obs_tray[i] - 1L)

  N_new_germs[idx] <- diff(c(0L, as.integer(alive_long$germinants[idx])))
  N_new_deaths[idx] <- diff(c(0L, as.integer(dead_long$deaths[idx])))
}

N_new_germs <- pmax(0L, N_new_germs)


data <- list("N_trays" = N_trays,
             "N_species" = N_species,
             "N_soil_types" = N_soil_types,
             "tray_ID" = tray_ID,
             "species_ID" = species_ID,
             "soil_ID" = soil_ID,
             "N_seeds_pot" = N_seeds_tray,
             "N_unique_obs" = N_unique_obs,
             "N_obs_tray" = N_obs_tray,
             "start_idx" = start_idx,
             "N_new_germs" = N_new_germs,
             "N_new_deaths" = N_new_deaths)

