plant.name <- function(x) {
  x <- clean_taxon_string(x)
  x[x == "#N/A"] <- ""
  x
}
spec.data$InsectOriginalName <- trimws(paste(clean_taxon_string(spec.data$Genus),
  clean_taxon_string(spec.data$Species), clean_taxon_string(spec.data$SubSpecies)))
spec.data$PlantOriginalName <- plant.name(spec.data$PlantGenusSpecies)
veg.data$PlantOriginalName <- plant.name(veg.data$PlantGenusSpecies)
plant.codes <- read.csv(file.path(raw.dir, "plantCodes.csv"), header=FALSE,
  col.names=c("PlantCode","OriginalName","CommonName"), fill=TRUE)
plant.query <- function(x) {
  x <- plant.name(x)
  named <- grepl("^[a-z]+ [a-z-]+$",x)
  substr(x[named],1,1) <- toupper(substr(x[named],1,1))
  x
}
spec.data$PlantQueryName <- plant.query(spec.data$PlantOriginalName)
veg.data$PlantQueryName <- plant.query(veg.data$PlantOriginalName)
plant.codes$QueryName <- plant.query(plant.codes$OriginalName)
plant.names <- c(spec.data$PlantQueryName, veg.data$PlantQueryName, plant.codes$QueryName)
taxa <- c(spec.data$InsectOriginalName, plant.names)
kingdom <- c(rep("Animalia", nrow(spec.data)), rep("Plantae", length(plant.names)))
lut <- reconcile_taxon_names(taxa, kingdom, c(spec.data$Family, rep("", length(plant.names))),
  cache_file=file.path(check.dir, "gbif_backbone_cache.csv"),
  overrides_file=c("prairie/dataPrep/relational/src/prairie_taxon_overrides.csv",
                   file.path(check.dir, "taxon_overrides_approved.csv")))
lut$NSourceRecords <- tabulate(match(paste(kingdom, clean_taxon_string(taxa)),
  paste(lut$Kingdom, lut$OriginalName)), nbins=nrow(lut))
write.csv(lut, file.path(check.dir,"taxon_name_mapping.csv"), row.names=FALSE)
write.csv(subset(lut, grepl("^REVIEW|UNCHECKED", Status)), file.path(check.dir,"taxa_needing_review.csv"), row.names=FALSE)
write.csv(subset(lut, Provisional), file.path(check.dir,"provisional_names.csv"), row.names=FALSE)
name <- replace_from_taxonomy(spec.data$InsectOriginalName, "Animalia", lut)
spec.data$GenusSpecies <- name
spec.data$GenusSpecies[!nzchar(clean_taxon_string(spec.data$Genus)) |
  !nzchar(clean_taxon_string(spec.data$Species)) |
  (tolower(trimws(spec.data$Species)) %in% c("sp","sp.","spp","spp.") &
   !nzchar(clean_taxon_string(spec.data$SubSpecies)))] <- NA_character_
changed <- which(name != spec.data$InsectOriginalName)
for (i in changed) {
  parts <- strsplit(name[i], " ", fixed=TRUE)[[1]]
  spec.data$Genus[i] <- parts[1]
  spec.data$Species[i] <- parts[2]
  spec.data$SubSpecies[i] <- paste(parts[-c(1,2)], collapse=" ")
}
spec.data$PlantGenusSpecies <- replace_from_taxonomy(spec.data$PlantQueryName, "Plantae", lut)
veg.data$PlantGenusSpecies <- replace_from_taxonomy(veg.data$PlantQueryName, "Plantae", lut)
plant.codes$CorrectedName <- replace_from_taxonomy(plant.codes$QueryName, "Plantae", lut)
write.csv(plant.codes, file.path(check.dir,"plant_code_mapping.csv"), row.names=FALSE)
# Fill absent plant names only from a unique field-code mapping. Keep the
# original label and list every disagreement or unresolved code for review.
apply.codes <- function(x, row.key, source) {
  pairs <- unique(plant.codes[c("PlantCode","CorrectedName")])
  ambiguous <- vctrs::vec_duplicate_detect(pairs["PlantCode"])
  code <- match(x$PlantCode,pairs$PlantCode)
  mapped <- pairs$CorrectedName[code]
  usable <- !is.na(code) & !ambiguous[code] & !is.na(mapped) & nzchar(mapped)
  blank <- !nzchar(x$PlantGenusSpecies)
  x$PlantIDSource <- ifelse(blank,"unidentified","recorded")
  fill <- blank & usable
  x$PlantGenusSpecies[fill] <- mapped[fill]
  x$PlantIDSource[fill] <- "field_code"
  review <- !is.na(x$PlantCode) & nzchar(x$PlantCode) &
    (!usable | (!blank & x$PlantGenusSpecies != mapped))
  write.csv(x[review,c(row.key,"PlantCode","PlantOriginalName","PlantGenusSpecies")],
    file.path(check.dir,paste0(source,"_plant_codes_review.csv")),row.names=FALSE)
  x
}
spec.data <- apply.codes(spec.data,"SpecimenRow","specimens")
veg.data <- apply.codes(veg.data,"VegRow","veg")
