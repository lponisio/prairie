rm(list=ls())

## relational database making
library(RSQLite)
library(tidyr)
library(readr)
library(glue)
library(lubridate)
library(stringr)


## specimen prep
library(igraph)
library(vegan)
library(fields)
library(fossil)
library(bipartite)
library(dplyr)
library(geosphere)

## Use the lab's computer-specific paths.
local.path <- local({
  source("~/lab_paths.R", local=TRUE)
  if (!exists("local.path", inherits=FALSE) || !dir.exists(local.path)) {
    stop("Check the Dropbox path for this computer in ~/lab_paths.R.")
  }
  normalizePath(local.path)
})

## *****************************************************************
## create relational database, add species IDs
## *****************************************************************

setwd(local.path)
source('prairie/dataPrep/relational/0_prep_climate.R')
source('prairie/dataPrep/relational/1prep.R')
source('prairie/dataPrep/relational/2make.R')
source('prairie/dataPrep/relational/3join.R')

## *****************************************************************
## prep specimen data
## *****************************************************************
rm(list=ls()[ls() != "local.path"])

setwd(file.path(local.path, "prairie/dataPrep"))
# Create a folder for data
save.dir <- "../data"
if(!dir.exists(save.dir)) {
  dir.create(save.dir, showWarnings = FALSE)
}

spec <-
  read.csv("../../prairie_saved/data/relational/traditional/specimens-complete.csv",
           stringsAsFactors=FALSE, na.strings=c("", "NA"))

## trait data
source("src/misc.R")
source("src/prepNets.R")
source("src/specialization.R")

spec$SampleRound <- as.character(spec$SampleRound)
spec$Date <- as.Date(spec$Date, format='%Y-%m-%d')
spec$Year <- format(spec$Date, '%Y')
spec$DoyStart<- as.numeric(strftime(spec$Date, format='%j'))

## create a master sheet of conditions from the original data
surveys.master <-
  read.csv("../../prairie_saved/data/relational/original/conditions.csv")


condition.cols <-  c("Site", "SampleRound",
                    "Transect", "BurnUnburned", "Block",
                    "Date", "TimeStart",
                    "TimeEnd", "TempStart", "TempEnd",
                    "WindStart", "WindEnd")

surveys.master$SampleRound <- as.character(surveys.master$SampleRound)
surveys.master <- surveys.master %>%
  filter(Method == "Net", !is.na(Date), Site != "", is.na(DuplicateOfConditionsRow)) %>%
  select(all_of(condition.cols))

surveys.master$Date <- as.Date(surveys.master$Date,
                                    format='%Y-%m-%d')

surveys.master$DoyStart<-
  as.numeric(strftime(surveys.master$Date,
                      format='%j'))

surveys.master$Year <- format(surveys.master$Date, '%Y')

## *****************************************************************
## mean across Site, Sampling Round, Year
## *****************************************************************

surveys.master.round.year <- surveys.master  %>%
  summarise(TempStart = mean(TempStart, na.rm = TRUE),
            TempEnd = mean(TempEnd, na.rm = TRUE),
            WindStart = mean(WindStart, na.rm = TRUE),
            WindEnd = mean(WindEnd, na.rm = TRUE), 
            .by = c(Year, Site, SampleRound))

## *****************************************************************
### prep spec data
## *****************************************************************
## Species names were checked in relational/1prep.R.
save(spec, file="../data/spec_all.Rdata")
write.csv(spec, file="../data/spec_all.csv", row.names=FALSE)

## ***********************************************************************
## site/species/sample round level pollinator data
## ***********************************************************************

bee.families <- c("Andrenidae", "Apidae", "Colletidae", "Halictidae",
                  "Megachilidae")

## Site, year level
site.sp.yr <- spec[!is.na(spec$GenusSpecies),] %>%
  summarise(Abundance = length(GenusSpecies),
            .by = c(Site, Year, GenusSpecies))

## Site, year, sampleround level
site.sp.yr.sr <- spec %>%
  filter(!is.na(GenusSpecies)) %>%
  summarise(Abundance = length(GenusSpecies),
            .by = c(Site, Year, SampleRound, GenusSpecies))

## Assign interactions where both partners are identified.
spec <- spec %>%
  mutate(PlantPolInteraction = if_else(
    !is.na(GenusSpecies) & !is.na(PlantGenusSpecies),
    paste(GenusSpecies, PlantGenusSpecies, sep=" | "), NA))

## Count all assigned bees. Richness and diversity use identified taxa.
shannon <- function(names) {
  counts <- table(names)
  if (!length(counts)) return(NA)
  vegan::diversity(counts)
}

site.sum <- spec %>%
  mutate(is.bee = Family %in% bee.families,
         is.bombus = is.bee & Genus %in% "Bombus") %>%
  summarise(SpecimenCount = n(),
            PollAbundance = n(),
            UnassignedFamily = sum(is.na(Family)),
            HBAbundance = sum(is.bee & GenusSpecies %in% "Apis mellifera"),
            BombusAbundance = sum(is.bombus),
            NonBombusHBAbundance = sum(is.bee & !is.na(Genus) &
                                        !Genus %in% c("Bombus", "Apis")),
            VisitedFloralRichness = n_distinct(PlantGenusSpecies, na.rm=TRUE),
            VisitedFloralDiversity = shannon(PlantGenusSpecies),
            BombusRichness = n_distinct(GenusSpecies[is.bombus], na.rm=TRUE),
            BombusDiversity = shannon(GenusSpecies[is.bombus]),
            BeeAbundance = sum(is.bee),
            BeeRichness = n_distinct(GenusSpecies[is.bee], na.rm=TRUE),
            BeeDiversity = shannon(GenusSpecies[is.bee]),
            IntRichness = n_distinct(PlantPolInteraction, na.rm=TRUE),
            IntDiversity = shannon(PlantPolInteraction),
            .by = c(Site, Year, SampleRound))

col.mets <- c("SpecimenCount", "PollAbundance", "UnassignedFamily",
              "HBAbundance", "BombusAbundance", "NonBombusHBAbundance",
              "VisitedFloralRichness", "BombusRichness", "BeeAbundance",
              "BeeRichness", "IntRichness")

print(paste("number of surveys before summary stats merge",
            nrow(surveys.master.round.year)))
site.sum <- merge(surveys.master.round.year,
                      site.sum,
                     all.x=TRUE)

site.sum[, col.mets][is.na(site.sum[, col.mets])] <- 0

print(paste("number of surveys after", nrow(site.sum)))

## write species-level summary data
write.csv(site.sp.yr, file='../data/sp_year.csv', row.names=FALSE)
write.csv(site.sp.yr.sr, file='../data/sp_year_sr.csv', row.names=FALSE)

## *******************************************************************
## create a giant plant-pollinator network to calculate specialization
## etc. across all sites
## *******************************************************************

## Calculate network properties
nets.all <- table(spec$PlantGenusSpecies, spec$GenusSpecies)
all.traits <- specieslevel(nets.all)

## calculate rarified plant.pol degree
rare.plants.degree <- apply(nets.all, 1, chao1)
rare.pols.degree <- apply(nets.all, 2, chao1)

traits <- data.frame(GenusSpecies= unlist(sapply(all.traits,
                                                 rownames)),
                     do.call(rbind, all.traits))

traits$r.degree <-  rare.pols.degree[match(traits$GenusSpecies,
                                           names(rare.pols.degree))]

traits$r.degree[is.na(traits$r.degree)] <-
  rare.plants.degree[match(traits$GenusSpecies[is.na(traits$r.degree)],
                           names(rare.plants.degree))]

rownames(traits) <- NULL

write.csv(traits, file='../data/network_traits.csv', row.names=FALSE)

## *******************************************************************
##  create site, sample round, year level networks for plant-pollinators
## *******************************************************************

dir.create("../data/networks", showWarnings = FALSE)
dir.create("../data/network_metrics", showWarnings = FALSE)
dir.create("../data/splevel_network_metrics", showWarnings = FALSE)

 
## Network metrics require both partners.
visits <- spec %>% filter(!is.na(PlantGenusSpecies), !is.na(GenusSpecies))
nets.sr <- makeNets(visits, net.type="YearSR")

## Bees only
nets.sr.bees <- makeNets(filter(visits, Family %in% bee.families),
                         net.type = "YearSR", poll.groups = "Bees")
sp.lev  <- nets.sr.bees$sp.lev
net.lev <- nets.sr.bees$net.lev

#species-level
if (nrow(sp.lev)) {
spec <- merge(spec,
              sp.lev[sp.lev$speciesType == "higher.level", ],
              by = c("Site", "Year", "SampleRound", "GenusSpecies"),
              all.x = TRUE)
spec$SpSiteYear <- NULL
spec$speciesType <- NULL

spec <- spec |> 
  rename(niche.overlap.SpLevel = niche.overlap)

}

# network-level
spec$SampleRound <- as.character(spec$SampleRound)
net.lev$SampleRound <- as.character(net.lev$SampleRound)
spec <- merge(spec, net.lev,
              by = c("Site", "Year", "SampleRound"),
              all.x = TRUE)

dim(spec)

## *******************************************************************
##  Data checks
## *******************************************************************

print(paste("Pollinator species", length(unique(spec$GenusSpecies))))
print(paste("Plant species", length(unique(spec$PlantGenusSpecies))))
print(paste("Pollinator genera", length(unique(spec$Genus))))
print(paste("Specimens", nrow(spec)))

## *******************************************************************
##  merge specimen data with site summaries
## *******************************************************************
## Add round summaries and retain sampled rounds with no bees.
round.keys <- c("Site", "Year", "SampleRound")
spec <- spec %>%
  rename_with(~paste0("Survey", .x), c(TempStart, TempEnd, WindStart, WindEnd)) %>%
  full_join(site.sum, by=round.keys, relationship="many-to-one")
spec$SiteSRYear <- paste(spec$Site, spec$SampleRound, spec$Year)

## ***********************************************************************
## site/specimen level plant data
## ***********************************************************************

veg <-
  read.csv("../../prairie_saved/data/relational/traditional/veg-complete.csv", na.strings=c("", "NA"))

veg$Date <- as.Date(veg$Date,  "%Y-%m-%d")
veg$Year <- format(veg$Date,  "%Y")


## Count plants recorded in quadrats. Empty quadrats still document survey effort.
veg.sp.site <- veg %>%
  filter(!is.na(PlantGenusSpecies), !grepl(" (sp|spp)[.]?$", PlantGenusSpecies)) %>%
  summarise(SpAbund = sum(PlantCount),
            .by = c(Site, Year, SampleRound, PlantGenusSpecies))

veg.site..yr.sr.sum <- veg %>%
  summarise(VegAbundance = sum(PlantCount[!is.na(PlantCode) | !is.na(PlantCount) |
                                           !is.na(PlantGenusSpecies)]),
            .by = c(Site, Year, SampleRound))

veg.richness <- veg.sp.site %>%
  summarise(VegRichness = n(),
            VegDiversity = if (anyNA(SpAbund) || sum(SpAbund) == 0) NA_real_ else diversity(SpAbund),
            .by = c(Site, Year, SampleRound))

veg.site..yr.sr.sum <- veg.site..yr.sr.sum %>%
  left_join(veg.richness, by=round.keys) %>%
  mutate(VegRichness = replace_na(VegRichness, 0L))

## Annual Chao1 richness based on observed plant records
veg.rare <- veg %>%
  filter(!is.na(PlantGenusSpecies), !grepl(" (sp|spp)[.]?$", PlantGenusSpecies)) %>%
  count(Site, Year, PlantGenusSpecies) %>%
  summarise(FlowerRareRichness = fossil::chao1(n), .by = c(Site, Year))

spec <- spec %>%
  mutate(Year=as.character(Year), SampleRound=as.character(SampleRound)) %>%
  left_join(mutate(veg.site..yr.sr.sum, SampleRound=as.character(SampleRound)), by=round.keys) %>%
  left_join(veg.rare, by=c("Site", "Year"))

## Count interactions recorded at only one site within a year or round.
interactions <- spec %>%
  filter(!is.na(PlantPolInteraction)) %>%
  distinct(Site, Year, SampleRound, PlantPolInteraction)

IntUniqueSiteYear <- interactions %>%
  distinct(Site, Year, PlantPolInteraction) %>%
  mutate(UniqueToSite = n_distinct(Site) == 1, .by = c(Year, PlantPolInteraction)) %>%
  summarise(UniqueIntSiteYear = sum(UniqueToSite), .by = c(Site, Year))

IntUniqueSiteSRYear <- interactions %>%
  mutate(UniqueToSite = n_distinct(Site) == 1,
         .by = c(Year, SampleRound, PlantPolInteraction)) %>%
  summarise(UniqueIntSiteYearSR = sum(UniqueToSite), .by = all_of(round.keys)) %>%
  left_join(IntUniqueSiteYear, by = c("Site", "Year"), relationship = "many-to-one")

spec.net <- spec %>%
  left_join(IntUniqueSiteSRYear, by = round.keys, relationship = "many-to-one") %>%
  mutate(UniqueIntSiteYearSR = replace_na(UniqueIntSiteYearSR, 0L))

write.csv(spec.net, file='../data/spec_net.csv',
          row.names=FALSE)

save(spec.net, file='../data/spec_net.Rdata')
