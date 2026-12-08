# Started Oct 27th 
# Started by Jaslyne Marek
# Preliminary analyses and plotting for MORA soil inoculation experiment
# Using germ_analyses as a reference


# housekeeping
rm(list = ls())
options(stringsAsFactors = FALSE)

# libraries
library(ggplot2)
library(dplyr)
library(reshape)
library(tidyverse)

# setting working directory

user <- Sys.info()[["user"]]
setwd("/Users/jasly/Git/morasoilinoculation/analyses")

# loading in the data!

alive <- read.csv('inputs/germination_data_messy.csv')
alive[is.na(alive)] <- 0
alive <- subset(alive, seed_species != 0)
alive <- subset(alive, soil_species != 0)
alive <- alive[, !grepl("_dead", names(alive))]



dead <- read.csv('inputs/dead_germinants_10_27.csv')
dead[is.na(dead)] <- 0 # all empty cells mean no germinants (of any kind) observed

#filtering out columns with halfdead data
dead_nohalf <- dead[, !grepl("halfdead", names(dead))]

dead_nohalf <- subset(dead_nohalf, soil_species != 0)
dead_nohalf <- subset(dead_nohalf, seed_species != 0)

# renaming DOY colnames to just be the numeric value
col_names_alive <- gsub("^X(\\d+)_alive$", "\\1", colnames(alive))
colnames(alive) <- (col_names_alive)

alive$'63' <- alive$'63' + alive$X63_halfdead
alive$'70' <- alive$'70' + alive$X70_halfdead
alive$'77' <- alive$'77' + alive$X77_halfdead
alive$'84' <- alive$'84' + alive$X84_halfdead
alive$'92' <- alive$'92' + alive$X92_halfdead
alive$'99' <- alive$'99' + alive$X99_halfdead
alive$'105' <- alive$'105' + alive$X105_halfdead
alive$'112' <- alive$'112' + alive$X112_halfdead
alive$'126' <- alive$'126' + alive$X126_halfdead
alive$'140' <- alive$'140' + alive$X140_halfdead
alive$'154' <- alive$'154' + alive$X154_halfdead
alive$'168' <- alive$'168' + alive$X168_halfdead
alive$'182' <- alive$'182' + alive$X182_halfdead
alive$'196' <- alive$'196' + alive$X196_halfdead
alive$'210' <- alive$'210' + alive$X210_halfdead
alive$'224' <- alive$'224' + alive$X224_halfdead2
alive$'238' <- alive$'238' + alive$X238_halfdead5

alive$X63_halfdead <- NULL
alive$X70_halfdead <- NULL
alive$X77_halfdead <- NULL
alive$X84_halfdead <- NULL
alive$X92_halfdead <- NULL
alive$X99_halfdead <- NULL
alive$X105_halfdead <- NULL
alive$X112_halfdead <- NULL
alive$X126_halfdead <- NULL
alive$X140_halfdead <- NULL
alive$X154_halfdead <- NULL
alive$X168_halfdead <- NULL
alive$X182_halfdead <- NULL
alive$X196_halfdead <- NULL
alive$X210_halfdead <- NULL
alive$X224_halfdead2 <- NULL
alive$X238_halfdead5 <- NULL

col_names_dead <- gsub("^X(\\d+)_dead$", "\\1", colnames(dead_nohalf))
colnames(dead_nohalf)<- (col_names_dead)


# cleaning up DOY to day since beginning of experiment, assuming seeds were planted on Sep 10th (DOY 253) according to soilinoculationDailyLog.txt

# selecting columns with DOY
target_cols <- c(6:48)

# making a vector with days since start of experiment (used sep 10th, 2025 to match with start of cold stratification documented insoilinoculatoinDailylog.txt. )
day_from_start <- c(43,	47,	50,	54,	57,	61,	64,	68,	71,	75,	78,	82,	85,	89,	93,	98,	105, 112,	119, 126, 133, 140,	147, 154, 161, 168,	175, 182,	189, 196,	204, 211,	217, 224,	238, 252, 266, 280,	294, 308,	322, 336, 350)

# switching the column names from DOY to day since experiment
colnames(alive)[target_cols] <- day_from_start

colnames(dead_nohalf)[target_cols] <- day_from_start
view(dead_nohalf)
view(alive)


# reshaping
alivelong <- melt(alive, id.var=c("soil_species", "seed_species", "inoculated_.", "pot", "notes"), measure.vars = c("43",	"47",	"50",	"54",	"57",	"61",	"64",	"68",	"71",	"75",	"78",	"82",	"85",	"89",	"93",	"98",	"105", "112",	"119", "126", "133", "140",	"147", "154", "161", "168",	"175", "182",	"189", "196",	"204", "211",	"217", "224",	"238", "252", "266", "280",	"294", "308",	"322", "336", "350"), variable.name = "day_from_start", value.name = "germinants")
names(alivelong) <- c("soil_species", "seed_species", "inoculated", "pot", "notes","day_from_start", "germinants")


deadlong <- melt(dead_nohalf, id.var=c("soil_species", "seed_species", "inoculated_.", "pot", "notes"), measure.vars = c("43",	"47",	"50",	"54",	"57",	"61",	"64",	"68",	"71",	"75",	"78",	"82",	"85",	"89",	"93",	"98",	"105", "112",	"119", "126", "133", "140",	"147", "154", "161", "168",	"175", "182",	"189", "196",	"204", "211",	"217", "224",	"238", "252", "266", "280",	"294", "308",	"322", "336", "350"), variable.name = "day_from_start", value.name = "germinants")
names(deadlong) <- c("soil_species", "seed_species", "inoculated", "pot", "notes", "day_from_start", "deaths")

alivelong$day_from_start <- as.numeric(as.character(alivelong$day_from_start))

deadlong$day_from_start <- as.numeric(as.character(deadlong$day_from_start))


# plotting germination by treatment
germination_by_treatment <- ggplot(alivelong, aes(x=as.numeric(day_from_start), y=germinants, color=as.factor(inoculated)))+
  geom_point() +
  facet_grid(seed_species~soil_species) +
  coord_cartesian(xlim = c(0,350))

ggsave(file = "./figures/updated_germination_by_treatment.pdf", plot = germination_by_treatment, dpi = 800, units = "mm", width = 150, height = 100)


# plotting deaths by treatment
deaths_by_treatment <- ggplot(deadlong, aes(x=as.numeric(day_from_start), y=germinants, color=as.factor(inoculated)))+
  geom_point() +
  facet_grid(seed_species~soil_species) +
  coord_cartesian(xlim = c(0,350))

ggsave(file = "./figures/updated_deaths_by_treatment.pdf", plot = deaths_by_treatment, dpi = 800, units = "mm", width = 150, height = 100)






# Nov 8th, 2026
# Remaking deaths and germination by treatment figures to include average numbers

avg_germ_plot <- ggplot(alivelong, aes(x = day_from_start, y = germinants, color = as.factor(inoculated)))+
  stat_summary(fun = "mean", geom = "line")+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))


ggsave(file = "./figures/updated_germination_by_treatment.pdf", plot = avg_germ_plot, dpi = 800, units = "mm", width = 150, height = 100)

avg_death_plot <- ggplot(deadlong, aes(x = day_from_start, y = deaths, color = as.factor(inoculated)))+
  stat_summary(fun = "mean", geom = "line")+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))


ggsave(file = "./figures/updated_deaths_by_treatment.pdf", plot = avg_death_plot, dpi = 800, units = "mm", width = 150, height = 100)

# Nov 13th, 2026

germ_raw <- read.csv("inputs/updated_germination_data_messy.csv")


# adding total germinant column to alive

alive$total_germ <- germ_raw$total_germ


# selecting columns to use for finding t50
day_cols <- c("43",	"47",	"50",	"54",	"57",	"61",	"64",	"68",	"71",	"75",	"78",	"82",	"85",	"89",	"93",	"98",	"105", "112",	"119", "126", "133", "140",	"147", "154", "161", "168",	"175", "182",	"189", "196",	"204", "211",	"217", "224",	"238", "252", "266", "280",	"294", "308",	"322", "336", "350")
days <- as.numeric(day_cols)

# making a new column and finding t50 by finding which day hits half of total_germ first

alive$t50 <- apply(alive, 1, function(row) {
  counts <- as.numeric(row[day_cols])
  target <- as.numeric(row["total_germ"])*0.5
  
  
  idx <- which(counts >= target)[1]
  return(days[idx])
})


t50_plot <- ggplot(alive, aes(x = as.factor(inoculated_.), y = t50))+
  stat_summary(
    fun.data = mean_se,
    geom = "errorbar")+
  stat_summary(
    fun = mean, 
    geom = "point")+
  facet_grid(seed_species~soil_species)+
  labs(y = "mean t50")

ggsave(file = "./figures/updated_T50_by_treatment.pdf", plot = t50_plot, dpi = 800, units = "mm", width = 150, height = 100)

germ_messy <- read.csv("inputs/updated_germination_data_messy.csv")

germ_messy$total_seeds <- germ_messy$total_germ *100/germ_messy$total_germ_percent

germ_messy$t50 <- alive$t50

write.csv(germ_messy, "inputs/updated_germination_data.csv", row.names = FALSE)




# Nov 20th


# Selecting rows of germination observations based on inoculation factor (i.e. control (0), 10%, 25%)
control_germs <- subset(alivelong, inoculated == 0)
ten_germs <- subset(alivelong, inoculated == 10)
twenty_five_germs <- subset(alivelong, inoculated == 25)


# Plotting the number of observed germinants over time with non-aggregated data

control_germ_plot <- ggplot(control_germs, aes(x = day_from_start, y = germinants, color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title ="0% Inoculation")


ten_germ_plot <- ggplot(ten_germs, aes(x = day_from_start, y = germinants, color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "10% Inoculation")


twenty_five_germ_plot <- ggplot(twenty_five_germs, aes(x = day_from_start, y = germinants, color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "25% Inoculation")

# saving the visualizations as one pdf 

pdf(file = "figures/germinants.pdf", width = 8, height = 6)

print(control_germ_plot)
print(ten_germ_plot)
print(twenty_five_germ_plot)

dev.off()

# Selecting rows of death observations based on inoculation factor (i.e 0%, 10%, 25%)

deadlong$total_seeds <- germ_messy$total_seeds
alivelong$total_seeds <- germ_messy$total_seeds


control_germs <- subset(alivelong, inoculated == 0)
ten_germs <- subset(alivelong, inoculated == 10)
twenty_five_germs <- subset(alivelong, inoculated == 25)
control_deaths <- subset(deadlong, inoculated == 0)
ten_deaths <- subset(deadlong, inoculated == 10)
twenty_five_deaths <- subset(deadlong, inoculated == 25)


# Plotting the number of observed deaths over time with non-aggregated data

control_deaths_plot <- ggplot(control_deaths, aes(x = day_from_start, y = deaths, color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "0% Inoculation")


ten_deaths_plot <- ggplot(ten_deaths, aes(x = day_from_start, y = deaths, color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "10% Inoculation")


twenty_five_deaths_plot <- ggplot(twenty_five_deaths, aes(x = day_from_start, y = deaths, color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "25% Inoculation")


# saving the visualizations as one pdf

pdf(file = "figures/deaths.pdf", width = 8, height = 6)

print(control_deaths_plot)
print(ten_deaths_plot)
print(twenty_five_deaths_plot)

dev.off()


# Working on plots with the relative percent of germinants to total seeds vs time


view(control_germs)

control_germ_plot_percent <- ggplot(control_germs, aes(x = day_from_start, y = (germinants/total_seeds)*100, color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "0% Inoculation", y = "germinants (as % of total number of seeds)")


ten_germ_plot_percent <- ggplot(ten_germs, aes(x = day_from_start, y = (germinants/total_seeds)*100, color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "10% Inoculation", y = "germinants (as % of total number of seeds)")


twenty_five_germ_plot_percent <- ggplot(twenty_five_germs, aes(x = day_from_start, y = (germinants/total_seeds)*100, color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "25% Inoculation", y = "germinants (as % of total number of seeds)")


# saving the visualizations
pdf(file = "figures/germinants_percent.pdf", width = 8, height = 6)

print(control_germ_plot_percent)
print(ten_germ_plot_percent)
print(twenty_five_germ_plot_percent)

dev.off()

# Working on plots with the relative percent of deaths to total seeds vs time

view(deadlong)



control_deaths_plot_percent <- ggplot(control_deaths, aes(x = day_from_start, y = (deaths/total_seeds)*100, color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "0% Inoculation", y = "deaths (as % of total number of seeds)")
control_deaths_plot_percent



ten_deaths_plot_percent <- ggplot(ten_deaths, aes(x = day_from_start, y = (deaths/total_seeds)*100, color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "10% Inoculation", y = "deaths (as % of total number of seeds)")



twenty_five_deaths_plot_percent <- ggplot(twenty_five_deaths, aes(x = day_from_start, y = (deaths/total_seeds)*100, color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "25% Inoculation", y = "deaths (as % of total number of seeds)")



# saving the visualizations

pdf(file = "figures/deaths_percent.pdf", width = 8, height = 6)

print(control_deaths_plot_percent)
print(ten_deaths_plot_percent)
print(twenty_five_deaths_plot_percent)

dev.off()





# November 22nd
# Working on points 3 and 4 of visualization request from Ken: representing germinants/deaths as cumulative over time

# Ordering dataframes for creating cumulative germination counts and making new column for cumulative germinants

# 0% inoculation

control_germs_cumulative <- control_germs[
  order(
    control_germs$soil_species,
    control_germs$seed_species,
    control_germs$pot,
    control_germs$day_from_start
  ),
]


control_germs_cumulative$cumulative_germs <- ave(
  control_germs_cumulative$germinants,
  control_germs_cumulative$soil_species,
  control_germs_cumulative$seed_species,
  control_germs_cumulative$pot,
  FUN = cummax
)

# 10% inoculation

ten_germs_cumulative <- ten_germs[
  order(
    ten_germs$soil_species,
    ten_germs$seed_species,
    ten_germs$pot,
    ten_germs$day_from_start
  ),
]


ten_germs_cumulative$cumulative_germs <- ave(
  ten_germs_cumulative$germinants,
  ten_germs_cumulative$soil_species,
  ten_germs_cumulative$seed_species,
  ten_germs_cumulative$pot,
  FUN = cummax
)

# 25% inoculation

twenty_five_germs_cumulative <- twenty_five_germs[
  order(
    twenty_five_germs$soil_species,
    twenty_five_germs$seed_species,
    twenty_five_germs$pot,
    twenty_five_germs$day_from_start
  ),
]


twenty_five_germs_cumulative$cumulative_germs <- ave(
  twenty_five_germs_cumulative$germinants,
  twenty_five_germs_cumulative$soil_species,
  twenty_five_germs_cumulative$seed_species,
  twenty_five_germs_cumulative$pot, 
  FUN = cummax
)

# making plots

control_germ_plot_cumulative <- ggplot(control_germs_cumulative, aes(x = day_from_start, y = cumulative_germs, color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "0% Inoculation")

ten_germ_plot_cumulative <- ggplot(ten_germs_cumulative, aes(x = day_from_start, y = cumulative_germs, color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "10% Inoculation")


twenty_five_germ_plot_cumulative <- ggplot(twenty_five_germs_cumulative, aes(x = day_from_start, y = cumulative_germs, color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "25% Inoculation")


# Saving visualizations
pdf(file = "figures/germinants_cumulative.pdf", width = 8, height = 6)

print(control_germ_plot_cumulative)
print(ten_germ_plot_cumulative)
print(twenty_five_germ_plot_cumulative)

dev.off()

# Doing the same as above but for deaths

# Ordering dataframes for creating cumulative germination counts and making new column for cumulative germinants

# 0% inoculation

control_deaths_cumulative <- control_deaths[
  order(
    control_deaths$soil_species,
    control_deaths$seed_species,
    control_deaths$pot,
    control_deaths$day_from_start
  ),
]


control_deaths_cumulative$cumulative_deaths <- ave(
  control_deaths_cumulative$deaths,
  control_deaths_cumulative$soil_species,
  control_deaths_cumulative$seed_species,
  control_deaths_cumulative$pot,
  FUN = cummax
)

# 10% inoculation

ten_deaths_cumulative <- ten_deaths[
  order(
    ten_deaths$soil_species,
    ten_deaths$seed_species,
    ten_deaths$pot,
    ten_deaths$day_from_start
  ),
]


ten_deaths_cumulative$cumulative_deaths <- ave(
  ten_deaths_cumulative$death,
  ten_deaths_cumulative$soil_species,
  ten_deaths_cumulative$seed_species,
  ten_deaths_cumulative$pot,
  FUN = cummax
)

# 25% inoculation

twenty_five_deaths_cumulative <- twenty_five_deaths[
  order(
    twenty_five_deaths$soil_species,
    twenty_five_deaths$seed_species,
    twenty_five_deaths$pot,
    twenty_five_deaths$day_from_start
  ),
]


twenty_five_deaths_cumulative$cumulative_deaths <- ave(
  twenty_five_deaths_cumulative$deaths,
  twenty_five_deaths_cumulative$soil_species,
  twenty_five_deaths_cumulative$seed_species,
  twenty_five_deaths_cumulative$pot, 
  FUN = cummax
)

# Making plots

control_death_plot_cumulative <- ggplot(control_deaths_cumulative, aes(x = day_from_start, y = cumulative_deaths, color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "0% Inoculation")


ten_death_plot_cumulative <- ggplot(ten_deaths_cumulative, aes(x = day_from_start, y = cumulative_deaths, color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "10% Inoculation")


twenty_five_death_plot_cumulative <- ggplot(twenty_five_deaths_cumulative, aes(x = day_from_start, y = cumulative_deaths, color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "25% Inoculation")


# Saving visualizations

pdf(file = "figures/deaths_cumulative.pdf", width = 8, height = 6)

print(control_death_plot_cumulative)
print(ten_death_plot_cumulative)
print(twenty_five_death_plot_cumulative)

dev.off()



# Doing the same above, but with percent of germinants/deaths relative to seeds.

control_germs_cumulative

control_germ_plot_percent_cumul <- ggplot(control_germs_cumulative, aes(x = day_from_start, y = pmin((cumulative_germs/total_seeds)*100, 100), color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  scale_y_continuous(
    breaks = c(0, 25, 50, 75, 100),
    labels = c("0", "25", "50", "75", "100")
  )+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "0% Inoculation", y = "cumulative germinants (as % of total number of seeds)")


ten_germ_plot_percent_cumul <- ggplot(ten_germs_cumulative, aes(x = day_from_start, y = pmin((cumulative_germs/total_seeds)*100,100), color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "10% Inoculation", y = "cumulative germinants (as % of total number of seeds)")


twenty_five_germ_plot_percent_cumul <- ggplot(twenty_five_germs_cumulative, aes(x = day_from_start, y = pmin((cumulative_germs/total_seeds)*100,100), color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "25% Inoculation", y = "cumulative germinants (as % of total number of seeds)")


# Saving visualizations
pdf(file = "figures/cumulative_germinants_percent.pdf", width = 8, height = 6)

print(control_germ_plot_percent_cumul)
print(ten_germ_plot_percent_cumul)
print(twenty_five_germ_plot_percent_cumul)

dev.off()
# For percent of cumulative deaths

control_death_plot_percent_cumul <- ggplot(control_deaths_cumulative, aes(x = day_from_start, y = pmin((cumulative_deaths/total_seeds)*100, 100), color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  scale_y_continuous(
    breaks = c(0, 25, 50, 75, 100),
    labels = c("0", "25", "50", "75", "100")
  )+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "0% Inoculation", y = "cumulative deaths (as % of total number of seeds)")


ten_death_plot_percent_cumul <- ggplot(ten_deaths_cumulative, aes(x = day_from_start, y = pmin((cumulative_deaths/total_seeds)*100,100), color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "10% Inoculation", y = "cumulative deaths (as % of total number of seeds)")


twenty_five_death_plot_percent_cumul <- ggplot(twenty_five_deaths_cumulative, aes(x = day_from_start, y = pmin((cumulative_deaths/total_seeds)*100,100), color = as.factor(pot)))+
  geom_line()+
  facet_grid(seed_species~soil_species)+
  coord_cartesian(xlim = c(0,350))+
  labs(title = "25% Inoculation", y = "cumulative deaths (as % of total number of seeds)")


# Saving visualizations
pdf(file = "figures/cumulative_deaths_percent.pdf", width = 8, height = 6)

print(control_death_plot_percent_cumul)
print(ten_death_plot_percent_cumul)
print(twenty_five_death_plot_percent_cumul)

dev.off()




# November 29th, 2026

# Saving related visualizations into one single pdf file instead of separate files.

write.csv(deadlong, "inputs/deadlong.csv", row.names = FALSE)
write.csv(alivelong, "inputs/alivelong.csv", row.names = FALSE)
