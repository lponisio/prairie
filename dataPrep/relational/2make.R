## *******************************************************
## create relational database
## *******************************************************

source('prairie/dataPrep/relational/src/misc.R')


dir.create("prairie_saved/data/relational/relational/tables",
           showWarnings = FALSE, recursive = TRUE)


library(RSQLite)
library(dplyr)

conditions <- read.csv("prairie_saved/data/relational/original/conditions.csv", as.is=TRUE,
                       colClasses=c(SampleRound="character"))
specimens <- read.csv("prairie_saved/data/relational/original/specimens.csv", as.is=TRUE)
geography <- read.csv("prairie_saved/data/relational/original/geography.csv", as.is=TRUE)
veg <- read.csv("prairie_saved/data/relational/original/veg.csv", as.is=TRUE)

## Rebuild the tables in one transaction.
con <- dbConnect(dbDriver("SQLite"), dbname="prairie_saved/prairie.db")
tryCatch(dbWithTransaction(con, {
## *******************************************************
## 1. Geographic information
## *******************************************************

## Temporarily identify site, block, transect combinations
keep <- c("Site", "BurnUnburned", "Block", "Transect")

geography$GeographyPK <- seq_len(nrow(geography))
geography$geo.code <- do.call(paste, c(geography[keep], sep=";"))
dbWriteTable(con, "tblGeography", geography, row.names=FALSE, overwrite=TRUE)

## Keep one lookup row per location. Multiple geography records require review.
geo.keys <- geography %>%
  summarise(GeographyFK = if (n() == 1) GeographyPK else NA_integer_,
            GeographyFKStatus = if (n() == 1) "matched" else "ambiguous",
            .by = all_of(keep))

conditions <- left_join(conditions, geo.keys, by=keep, na_matches="never")
specimens <- left_join(specimens, geo.keys, by=keep, na_matches="never")
veg <- left_join(veg, geo.keys, by=keep, na_matches="never")

conditions$GeographyFKStatus[is.na(conditions$GeographyFKStatus)] <- "unmatched"
specimens$GeographyFKStatus[is.na(specimens$GeographyFKStatus)] <- "unmatched"
veg$GeographyFKStatus[is.na(veg$GeographyFKStatus)] <- "unmatched"

write.csv(dbReadTable(con, "tblGeography"),
          file="prairie_saved/data/relational/relational/tables/geography.csv",
          row.names=FALSE, na="")

## *******************************************************
## 2. Conditions
## *******************************************************


conditions$ConditionsPK <- seq_len(nrow(conditions))
dbWriteTable(con, "tblConditions", conditions, row.names=FALSE, overwrite=TRUE)

## Only dated surveys with a complete location can validate a collection.
keep <- c("Site", "BurnUnburned", "Block", "Transect", "Date")
cond <- conditions %>%
  filter(is.na(DuplicateOfConditionsRow),
         if_all(all_of(keep), ~ !is.na(.x) & trimws(.x) != ""))

## For each transect and date, assign the conditions key only when unique.
cond.keys <- cond %>%
  summarise(ConditionsFK = if (n() == 1) ConditionsPK else NA_integer_,
            ConditionsFKStatus = if (n() == 1) "matched" else "ambiguous",
            .by = all_of(keep))

## A recorded round can distinguish two surveys on the same transect and date.
match.conditions <- function(records) {
  records <- left_join(records, cond.keys, by=keep, na_matches="never")
  records$ConditionsFKStatus[is.na(records$ConditionsFKStatus)] <- "unmatched"

  if ("SampleRound" %in% names(records)) {
    recorded <- !is.na(records$SampleRound) & records$SampleRound != ""
    ambiguous <- recorded & records$ConditionsFKStatus == "ambiguous"
    if (any(ambiguous)) {
      round.keys <- c(keep, "SampleRound")
      rounds <- cond %>%
        summarise(ConditionsFK = if (n() == 1) ConditionsPK else NA_integer_,
                  ConditionsFKStatus = if (n() == 1) "matched" else "ambiguous",
                  .by = all_of(round.keys))
      observations <- records[ambiguous, round.keys]
      observations$SampleRound <- as.character(observations$SampleRound)
      matched <- left_join(observations, rounds, by=round.keys, na_matches="never")
      records$ConditionsFK[ambiguous] <- matched$ConditionsFK
      records$ConditionsFKStatus[ambiguous] <- coalesce(matched$ConditionsFKStatus, "unmatched")
    }
    survey.round <- conditions$SampleRound[match(records$ConditionsFK, conditions$ConditionsPK)]
    conflict <- recorded & !is.na(survey.round) & records$SampleRound != survey.round
    records$ConditionsFK[conflict] <- NA_integer_
    records$ConditionsFKStatus[conflict] <- "round_conflict"
  }

  records$SampleRound <- conditions$SampleRound[match(records$ConditionsFK, conditions$ConditionsPK)]
  records
}

specimens <- match.conditions(specimens)
veg <- match.conditions(veg)

## Keep unresolved rows for review. 3join.R exports matched records only.
fix.cond <- subset(conditions, GeographyFKStatus != "matched")
fix.spec <- subset(specimens, GeographyFKStatus != "matched" | ConditionsFKStatus != "matched")
fix.veg <- subset(veg, GeographyFKStatus != "matched" | ConditionsFKStatus != "matched")

write.csv(fix.cond, "prairie_saved/data/cleaning/conditions_join_review.csv", row.names=FALSE)
write.csv(fix.spec, "prairie_saved/data/cleaning/specimens_join_review.csv", row.names=FALSE)
write.csv(fix.veg, "prairie_saved/data/cleaning/veg_join_review.csv", row.names=FALSE)

write.csv(dbReadTable(con, "tblConditions"),
          file="prairie_saved/data/relational/relational/tables/conditions.csv",
          row.names=FALSE, na="")

## *******************************************************
## 3. Insect species:
## *******************************************************


keep <- c("Order", "Family", "Genus", "SubGenus", "Species", "SubSpecies",
          "Sex", "Determiner", "Author", "Caste", "GenusSpecies", "InsectOriginalName")
keep <- intersect(keep, names(specimens))
insects <- unique(specimens[keep])
specimens$InsectFK <- vctrs::vec_match(specimens[keep], insects)
insects$InsectPK <- seq_len(nrow(insects))

dbWriteTable(con, "tblInsect", insects, row.names=FALSE, overwrite=TRUE)
write.csv(dbReadTable(con, "tblInsect"),
          file="prairie_saved/data/relational/relational/tables/insect.csv",
          row.names=FALSE, na="")

## *******************************************************
## 4. Plant species:
## *******************************************************

keep <- c('PlantGenusSpecies')
plants <- c(specimens[keep][[1]], veg[keep][[1]])
plants <- sort(unique(plants))


plants <- plants[nzchar(plants)]
plant.parts <- strsplit(plants, " ", fixed=TRUE)
plants <- data.frame(PlantPK=seq_along(plants),
                     PlantGenusSpecies=plants,
                     PlantGenus=vapply(plant.parts, "[", character(1), 1),
                     PlantSpecies=vapply(plant.parts, "[", character(1), 2),
                     PlantEpi=vapply(plant.parts, "[", character(1), 3),
                     PlantSubSpeciesVar=vapply(plant.parts, "[", character(1), 4))

dbWriteTable(con, "tblPlant", plants, row.names=FALSE, overwrite=TRUE)
specimens$PlantFK <- plants$PlantPK[match(specimens$PlantGenusSpecies, plants$PlantGenusSpecies)]
veg$PlantFK <- plants$PlantPK[match(veg$PlantGenusSpecies, plants$PlantGenusSpecies)]

write.csv(dbReadTable(con, "tblPlant"),
          file="prairie_saved/data/relational/relational/tables/plant.csv",
          row.names=FALSE, na="")

## *******************************************************
## 5. Specimens:
## *******************************************************


## The original specimen row identifies exact copies for downstream counting.
drop <- c(setdiff(names(insects), "InsectPK"), "PlantGenusSpecies")
specimens <- specimens[setdiff(names(specimens), drop)]
dbWriteTable(con, 'tblSpecimens', specimens, row.names=FALSE, overwrite=TRUE)

write.csv(dbReadTable(con, 'tblSpecimens'),
          file='prairie_saved/data/relational/relational/tables/specimens.csv',
          row.names=FALSE, na="")

print(paste("before traditional, dim=", nrow(specimens)))

## *******************************************************
## 6. quadrats:
## *******************************************************


## Retain every quadrat row, including repeated observations and empty quadrats.
veg$PlantGenusSpecies <- NULL
dbWriteTable(con, 'tblVeg', veg, row.names=FALSE,
             overwrite=TRUE)

write.csv(dbReadTable(con, 'tblVeg'),
          file='prairie_saved/data/relational/relational/tables/veg.csv',
          row.names=FALSE, na="")

print(paste("before veg traditional, dim=", nrow(veg)))
## *******************************************************

}), finally=dbDisconnect(con))
