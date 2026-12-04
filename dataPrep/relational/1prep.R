## *******************************************************
## make files for use in relational database
## *******************************************************

source('prairie/dataPrep/relational/src/misc.R')

dir.create("prairie_saved/data/relational/original",
           showWarnings = FALSE, recursive = TRUE)

## Compare all raw fields before converting numbers, dates, or missing values.
spec.raw <- read.csv("prairie_saved/data/raw/specimens.csv",
                     colClasses="character", na.strings=NULL)
duplicate.specimens <- duplicated(spec.raw)
specimen.rows <- seq_len(nrow(spec.raw))
first.rows <- vctrs::vec_match(spec.raw, spec.raw)

duplicate.review <- spec.raw[duplicate.specimens, ]
duplicate.review$RawDate <- duplicate.review$Date
duplicate.review$DuplicateOfSpecimenRow <- first.rows[duplicate.specimens]
duplicate.review$SpecimenRow <- specimen.rows[duplicate.specimens]
dir.create("prairie_saved/data/cleaning", showWarnings=FALSE, recursive=TRUE)
write.csv(duplicate.review, "prairie_saved/data/cleaning/duplicate_specimen_rows.csv",
          row.names=FALSE)

spec.data <- type.convert(spec.raw[!duplicate.specimens, ], as.is=TRUE)

## *******************************************************
## next we will create the data structures that that we
## will use to construct our relational database
## *******************************************************

print(paste("original number of specimens", nrow(spec.data)))

## ****************************** !!!!
## BEWARE year format
## ****************************** !!!!
print("spec data date format")
print(head(spec.data$Date))
date.format.spec <-  "%y%m%d"
print(date.format.spec)

spec.data$RawDate <- as.character(spec.data$Date)
spec.data$DuplicateOfSpecimenRow <- NA_integer_
spec.data$SpecimenRow <- specimen.rows[!duplicate.specimens]
spec.data$Date <- as.Date(as.character(spec.data$Date), date.format.spec)

spec.data$Year <- format(spec.data$Date, "%Y")

spec.data$Method <- NA
spec.data$Method[spec.data$Year == "2025"] <- "Net"

## check sites
unique(spec.data$Site)

spec.data$PlantGenusSpecies <- fix.white.space(spec.data$PlantGenusSpecies)

## ## add plant data
## plant.keys <- read.csv("prairie_saved/data/raw/plant.csv", stringsAsFactors=FALSE)

## plant.keys$PlantGenusSpecies <- fix.white.space(plant.keys$PlantGenusSpecies)

## ## check plant IDs
## plants <- sort(unique(plant.keys$PlantGenusSpecies))

## ## checked.plant.names <- TPL(plants)

## ## write.csv(checked.plant.names , file="checkedfloralnames.csv")


## spec.data$PlantGenusSpecies <- plant.keys$PlantGenusSpecies[
##                                               match(spec.data$FieldPlantID,
##                                                         plant.keys$Code)]

## print("field plant IDs without a match")
## unique(spec.data$FieldPlantID[is.na(spec.data$PlantGenusSpecies)])

## assign species IDs *********************************************
source('prairie/dataPrep/speciesIDs/AssignSpecies.R')

## *******************************************************
## create conditions file

data.weather <- read.csv("prairie_saved/data/raw/weather.csv")

unique(data.weather$Site)

print("weather data date format")
print(head(data.weather$Date))
date.format.weather <-  "%y%m%d"
print(date.format.weather)

data.weather$RawDate <- as.character(data.weather$Date)
data.weather$Date <- as.Date(as.character(data.weather$Date), date.format.weather)

check.data.weather <- aggregate(data.weather$TimeStart,
                                list(site = data.weather$Site,
                                     date = data.weather$Date,
                                     block = data.weather$Block,
                                     transect = data.weather$Transect),
                                length)  

check.data.weather

## write unique data to a table
## Keep the field-recorded rounds, including rounds spanning multiple dates.
data.weather$DuplicateOfConditionsRow <- ifelse(duplicated(data.weather),
  vctrs::vec_match(data.weather, data.weather), NA_integer_)
data.weather <- dplyr::mutate(data.weather, Year=as.integer(format(Date, "%Y")))
## In the synced weather file, WithVeg identifies the previously recorded net surveys.
## Other rows have no confirmed net effort.
if (!"Method" %in% names(data.weather)) {
  data.weather$Method <- ifelse(data.weather$Veg == "WithVeg", "Net", NA_character_)
}
## Add one PRISM summary per site, year, and recorded round.
climate.file <- "prairie/data/climate/climate.csv"
if (!file.exists(climate.file)) {
  stop("Run prairie/dataPrep/relational/0_prep_climate.R before 1prep.R.")
}
climate.round <- read.csv(climate.file, colClasses=c(SampleRound="character"))
climate.round$Site <- dplyr::recode(climate.round$Site,
  "Turtle Flats"="TF", "North Bottomland"="NB", "South Bottomland"="SB",
  "Meadowlark"="ML", "Dorris Ranch"="DR", "Sorrenson"="SO")
climate.keys <- c("Site", "Year", "SampleRound")
if (anyDuplicated(climate.round[climate.keys])) {
  stop("Climate summaries must have one row per site, year, and sample round.")
}
data.weather <- dplyr::mutate(data.weather, SampleRound=as.character(SampleRound))
data.weather <- dplyr::left_join(data.weather, climate.round, by=climate.keys,
                                 relationship="many-to-one", na_matches="never")

write.csv(data.weather,
          file="prairie_saved/data/relational/original/conditions.csv",
          row.names=FALSE)
## *******************************************************

data.geo <- read.csv("prairie_saved/data/raw/geography.csv")

data.geo$SiteBlockTransect <- paste(data.geo$Site,
                                    data.geo$BurnUnburned,
                                    data.geo$Block,
                                    data.geo$Transect,
                                    sep="-")


table(data.geo$SiteBlockTransect)[table(data.geo$SiteBlockTransect) > 1]


## Keep duplicate locations visible to the geography checks in 2make.R.

table(data.geo$SiteBlockTransect)


## write unique data to a table
write.csv(data.geo, file="prairie_saved/data/relational/original/geography.csv",
          row.names=FALSE)


## *******************************************************
## veg
## *******************************************************

veg.data <- read.csv("prairie_saved/data/raw/veg.csv")

## veg.data$PlantGenusSpecies <- plant.keys$PlantGenusSpecies[
##   match(veg.data$PlantCode,
##         plant.keys$Code)]

## print("field plant IDs without a match")
## unique(veg.data$PlantCode[is.na(veg.data$PlantGenusSpecies)])


veg.data$PlantGenusSpecies[veg.data$PlantGenusSpecies == "NA"] <- ""
veg.data$PlantGenusSpecies[veg.data$PlantGenusSpecies == "#N/A"] <- ""

## CHECK DATE FORMAT
print("veg data date format")
print(head(veg.data$Date))
date.format.veg <-  "%y%m%d"
veg.data$VegRow <- seq_len(nrow(veg.data))
veg.data$RawDate <- as.character(veg.data$Date)
veg.data$Date <- as.Date(as.character(veg.data$Date), date.format.veg)
veg.data$Year <- format(veg.data$Date, "%Y")
print("double check date format")
print(head(veg.data$Date))

## Check pollinator determinations and plant names before exporting both tables.
raw.dir <- "prairie_saved/data/raw"
check.dir <- "prairie_saved/data/cleaning/taxonomy"
dir.create(check.dir, recursive=TRUE, showWarnings=FALSE)
source("prairie/dataPrep/relational/src/taxonomy_gbif.R")
source("prairie/dataPrep/relational/src/check_prairie_taxa.R")

write.csv(spec.data, "prairie_saved/data/relational/original/specimens.csv", row.names=FALSE)
write.csv(veg.data, file="prairie_saved/data/relational/original/veg.csv",
          row.names=FALSE)
