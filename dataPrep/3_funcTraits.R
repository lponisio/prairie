library(tidyverse)
library(FD)

## Use the lab's computer-specific paths.
local.path <- local({
  source("~/lab_paths.R", local=TRUE)
  if (!exists("local.path", inherits=FALSE) || !dir.exists(local.path)) {
    stop("Check the Dropbox path for this computer in ~/lab_paths.R.")
  }
  normalizePath(local.path)
})
setwd(file.path(local.path,"prairie/dataPrep"))
source("src/calcFuncUniqOrig.R")

## Load specimen and trait data
load("../data/spec_net.Rdata")
trait.file <- "../../prairie_saved/data/raw/pisgah_bee_traits.csv"
if (!file.exists(trait.file)) stop("Missing prairie trait input: ", trait.file)
traits <- read.csv(trait.file, na.strings=c("","NA"),strip.white=TRUE)

## Same six traits and weights as the original prairie analysis
bee.traits <- c("NestLocation", "NestConstruction", "Sociality", "MeanITD",
                "PollenCarry", "d")
bee.weights <- c(0.5, 0.5, 1, 1, 1, 1)
traits <- traits[, c("GenusSpecies", bee.traits)]
traits$GenusSpecies <- trimws(traits$GenusSpecies)
# Match both original and corrected names through the same taxon lookup used in 1prep.
lut <- read.csv("../../prairie_saved/data/cleaning/taxonomy/taxon_name_mapping.csv")
lut <- subset(lut, Kingdom=="Animalia")
idx <- match(traits$GenusSpecies,lut$OriginalName)
traits$GenusSpecies[!is.na(idx)] <- lut$CorrectedName[idx[!is.na(idx)]]
traits <- unique(traits[!is.na(traits$GenusSpecies) & traits$GenusSpecies %in% spec.net$GenusSpecies, ])
if (anyDuplicated(traits$GenusSpecies)) stop("Conflicting trait rows for a species")
for (k in c("MeanITD","d")) {
  value <- suppressWarnings(as.numeric(as.character(traits[[k]])))
  if (any(!is.na(traits[[k]]) & !is.finite(value))) stop("Invalid numeric trait in ",k)
  traits[[k]] <- value
}
traits$Sociality <- as.factor(traits$Sociality)
traits$NestLocation <- as.factor(traits$NestLocation)
traits$NestConstruction <- as.factor(traits$NestConstruction)
traits$PollenCarry <- as.factor(traits$PollenCarry)

rownames(traits) <- traits$GenusSpecies
traits$GenusSpecies <- NULL
traits <- traits[rowSums(!is.na(traits)) > 0, , drop=FALSE]

## Calculate community abundances at each of the three original scales.
spec.net$Year <- as.integer(spec.net$Year)
bees <- filter(spec.net,!is.na(SpecimenRow))
events <- read.csv("../../prairie_saved/data/relational/traditional/conditions-complete.csv",
  colClasses=c(SampleRound="character"),na.strings=c("","NA")) %>%
  filter(!is.na(Site), !is.na(Date), is.na(DuplicateOfConditionsRow), tolower(Method)=="net")
events <- distinct(events, Site, Year, SampleRound)
site <- make.comm.matrix(bees, events, "Site", rownames(traits), "Site")
site.year <- make.comm.matrix(bees, events, c("Site", "Year"), rownames(traits), "SiteYear")
site.year.sr <- make.comm.matrix(bees, events, c("Site", "Year", "SampleRound"),
                                rownames(traits), "SiteYearSR")

## Use the same trait distances for all three scales.
abundance <- rbind(site$a, site.year$a, site.year.sr$a)
out <- calcFuncUniqOrigComm(traits, bee.weights, abundance, corr="lingoes")
# Preserve prairie conventions for the existing species columns: scale within
# community, using the unweighted centroid for originality.
z.score <- function(x) if (length(x)>1 && isTRUE(sd(x)>0)) as.numeric(scale(x)) else rep(NA_real_,length(x))
roles <- out$by.comm.mets %>% mutate(uniq=z.score(uniq),originality=z.score(unweightedOriginality),.by=commID)

## Append results by site, site-year, and site-year-round.
spec.net <- add.community.traits(spec.net, site, "Site", "Site", out, roles)
spec.net <- add.community.traits(spec.net, site.year, c("Site", "Year"),
                                 "SiteYear", out, roles)
spec.net <- add.community.traits(spec.net, site.year.sr, c("Site", "Year", "SampleRound"),
                                 "SiteYearSR", out, roles)

save(spec.net,file="../data/spec_traits.Rdata")
write.csv(spec.net,"../data/spec_traits.csv",row.names=FALSE,na="")
