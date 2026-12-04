library(tidyverse)
library(FD)

rm(list=ls())

## Use the lab's computer-specific paths.
source(if (file.exists("~/get_lab_path.R")) "~/get_lab_path.R" else "C:/get_lab_path.R")
local.path <- get.lab.path()


setwd(file.path(local.path,"prairie/dataPrep"))
source("src/calcFuncUniqOrig.R")
source("relational/src/taxonomy_gbif.R")

## Load specimen and trait data
load("../data/spec_net.Rdata")
spec.net$Year <- as.integer(spec.net$Year)
bee.families <- c("Andrenidae", "Apidae", "Colletidae", "Halictidae",
                  "Megachilidae")
bees <- filter(spec.net, !is.na(SpecimenRow), Family %in% bee.families)
trait.file <- "../../prairie_saved/data/raw/pisgah_bee_traits.csv"
traits <- read.csv(trait.file, na.strings=c("","NA"),strip.white=TRUE)

## Same six traits and weights as the original prairie analysis
bee.traits <- c("NestLocation", "NestConstruction", "Sociality", "MeanITD",
                "PollenCarry", "d")
bee.weights <- c(0.5, 0.5, 1, 1, 1, 1)
traits <- traits[, c("GenusSpecies", bee.traits)]
## Apply the same name corrections as relational prep.
lut <- read.csv("../../prairie_saved/data/cleaning/taxonomy/taxon_name_mapping.csv")
traits <- prep.bee.traits(traits, bees$GenusSpecies, lut)
traits$Sociality <- as.factor(traits$Sociality)
traits$NestLocation <- as.factor(traits$NestLocation)
traits$NestConstruction <- as.factor(traits$NestConstruction)
traits$PollenCarry <- as.factor(traits$PollenCarry)

rownames(traits) <- traits$GenusSpecies
traits$GenusSpecies <- NULL
traits <- traits[rowSums(!is.na(traits)) > 0, , drop=FALSE]

## Calculate functional diversity for each sampled round.
round.keys <- c("Site", "Year", "SampleRound")
events <- read.csv("../../prairie_saved/data/relational/traditional/conditions-complete.csv",
  colClasses=c(SampleRound="character"),na.strings=c("","NA")) %>%
  filter(!is.na(Site), !is.na(Date), !is.na(SampleRound),
         is.na(DuplicateOfConditionsRow), tolower(Method)=="net")

site.year.sr <- make.comm.matrix(bees, events, round.keys, rownames(traits), "SiteYearSR")
fd <- calc.community.fd(traits, bee.weights, site.year.sr$a, corr="lingoes")
spec.net <- add.community.traits(spec.net, site.year.sr, round.keys, "SiteYearSR", fd)

save(spec.net,file="../data/spec_traits.Rdata")
write.csv(spec.net,"../data/spec_traits.csv",row.names=FALSE,na="")
