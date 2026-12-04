library(RSQLite)
export.traditional <- function() {
  con <- dbConnect(SQLite(),"prairie_saved/prairie.db")
  on.exit(dbDisconnect(con))
  dest <- "prairie_saved/data/relational/traditional"
  dir.create(dest, recursive=TRUE, showWarnings=FALSE)
  read.tbl <- function(name) dbReadTable(con,paste0("tbl",name))
  cond <- read.tbl("Conditions")
  ## Specimens with one matching conditions record
  res.complete <- dbGetQuery(con, "
    SELECT s.*, i.[Order], i.Family,
           i.Genus, i.SubGenus, i.Species,
           i.SubSpecies, i.Sex, i.Determiner,
           i.Author, i.Caste, i.GenusSpecies,
           i.InsectOriginalName, p.PlantGenusSpecies, p.PlantGenus,
           p.PlantSpecies, p.PlantEpi, p.PlantSubSpeciesVar,
           c.Site AS SurveySite, c.BurnUnburned AS SurveyBurnUnburned, c.Block AS SurveyBlock,
           c.Transect AS SurveyTransect, c.Date AS SurveyDate, c.Method AS SurveyMethod, c.Veg AS SurveyVeg,
           c.TimeStart, c.WeatherStart, c.CloudCoverStart,
           c.WindStart, c.TempStart, c.TimeEnd,
           c.WeatherEnd, c.CloudCoverEnd, c.WindEnd,
           c.TempEnd, c.Notes AS SurveyNotes, c.RawDate AS SurveyRawDate,
           c.DuplicateOfConditionsRow, c.Year AS SurveyYear, c.SampleRound AS SurveySampleRound,
           g.Site AS GeoSite, g.BurnUnburned AS GeoBurnUnburned, g.Block AS GeoBlock,
           g.Transect AS GeoTransect, g.StartEnd, g.CRS,
           g.Lat, g.Long, g.County,
           g.State, g.Country, g.Locality,
           g.YearLastBurned, g.SiteBlockTransect, g.[geo.code]
    FROM tblSpecimens s
    LEFT JOIN tblInsect i ON s.InsectFK = i.InsectPK
    LEFT JOIN tblPlant p ON s.PlantFK = p.PlantPK
    JOIN tblConditions c ON s.ConditionsFK = c.ConditionsPK
       AND s.Site = c.Site
       AND s.BurnUnburned = c.BurnUnburned
       AND s.Block = c.Block
       AND s.Transect = c.Transect
       AND s.Date = c.Date
    LEFT JOIN tblGeography g ON s.GeographyFK = g.GeographyPK
    WHERE s.ConditionsFKStatus = 'matched'
    ORDER BY s.SpecimenRow")

  ## Veg with one matching conditions record
  veg.complete <- dbGetQuery(con, "
    SELECT v.*, p.PlantGenusSpecies, p.PlantGenus,
           p.PlantSpecies, p.PlantEpi, p.PlantSubSpeciesVar,
           c.Site AS SurveySite, c.BurnUnburned AS SurveyBurnUnburned, c.Block AS SurveyBlock,
           c.Transect AS SurveyTransect, c.Date AS SurveyDate, c.Method, c.Veg AS SurveyVeg,
           c.TimeStart, c.WeatherStart, c.CloudCoverStart,
           c.WindStart, c.TempStart, c.TimeEnd,
           c.WeatherEnd, c.CloudCoverEnd, c.WindEnd,
           c.TempEnd, c.Notes AS SurveyNotes, c.RawDate AS SurveyRawDate,
           c.DuplicateOfConditionsRow, c.Year AS SurveyYear, c.SampleRound AS SurveySampleRound,
           g.Site AS GeoSite, g.BurnUnburned AS GeoBurnUnburned, g.Block AS GeoBlock,
           g.Transect AS GeoTransect, g.StartEnd, g.CRS,
           g.Lat, g.Long, g.County,
           g.State, g.Country, g.Locality,
           g.YearLastBurned, g.SiteBlockTransect, g.[geo.code]
    FROM tblVeg v
    LEFT JOIN tblPlant p ON v.PlantFK = p.PlantPK
    JOIN tblConditions c ON v.ConditionsFK = c.ConditionsPK
       AND v.Site = c.Site
       AND v.BurnUnburned = c.BurnUnburned
       AND v.Block = c.Block
       AND v.Transect = c.Transect
       AND v.Date = c.Date
    LEFT JOIN tblGeography g ON v.GeographyFK = g.GeographyPK
    WHERE v.ConditionsFKStatus = 'matched'
    ORDER BY v.VegRow")

  write.csv(res.complete,file.path(dest,"specimens-complete.csv"),row.names=FALSE,na="")
  write.csv(veg.complete,file.path(dest,"veg-complete.csv"),row.names=FALSE,na="")
  save(res.complete,file=file.path(dest,"specimens-complete.Rdata"))
  save(veg.complete,file=file.path(dest,"veg-complete.Rdata"))
  # A zero is justified only on an actual survey with no possible specimen.
  keys <- c("Site","BurnUnburned","Block","Transect","Date")
  raw.spec <- read.tbl("Specimens")
  unique.spec <- raw.spec[is.na(raw.spec$DuplicateOfSpecimenRow), ]
  uncertain <- unique.spec[unique.spec$ConditionsFKStatus != "matched",keys,drop=FALSE]
  valid <- !is.na(cond$Method) & tolower(cond$Method)=="net" & complete.cases(cond[keys]) &
    !is.na(cond$Site) & nzchar(cond$Site) & is.na(cond$DuplicateOfConditionsRow)
  known <- valid & !vctrs::vec_in(cond[keys],uncertain,na_equal=FALSE)
  cond$SpecimenCount <- tabulate(unique.spec$ConditionsFK,nbins=nrow(cond))
  cond$SpecimenCount[!known | is.na(known)] <- NA_integer_
  write.csv(cond,file.path(dest,"conditions-complete.csv"),row.names=FALSE,na="")

  ## Report source rows missing from each complete table
  veg.rows <- dbGetQuery(con, "SELECT VegRow FROM tblVeg")$VegRow
  message("specimens-complete: ", nrow(res.complete), " rows; ",
          sum(!raw.spec$SpecimenRow %in% res.complete$SpecimenRow), " source rows lost in join")
  message("veg-complete: ", nrow(veg.complete), " rows; ",
          sum(!veg.rows %in% veg.complete$VegRow), " source rows lost in join")
}
export.traditional()
