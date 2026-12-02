library(tidyverse)

veg_lt <- read_csv("pugent_saved/data/raw/veg.csv")

## Change column names to match the spec data
colnames(veg_lt) <- c( "X", "Site", "Year", "Date", "SampleRound",      
                       "Transect", "Quadrat", "PlantCode", "Count", "PlantFamily",      
                      "PlantGenusSpecies")

cols_to_keep <- c("Site", "Year", "Date", "SampleRound", "Transect", 
                  "Quadrat", "PlantCode",
                  "PlantGenusSpecies",
                  "Count")

## Filter the two complexes that we did not sampled
veg_lt <- veg_lt %>% select(all_of(cols_to_keep)) %>% 
  mutate(Count = round(Count))

veg_lt$Count <- as.numeric(veg_lt$Count)

#Format date
print("veg data date format")
print(head(veg_lt$Date))
date.format.veg <-  "%m/%d/%y"
print(date.format.veg)

veg_lt$Date <- as.Date(as.character(veg_lt$Date), "%Y%m%d")
veg_lt$Year <- format(veg_lt$Date, "%Y")
veg_lt$Date <- format(veg_lt$Date, date.format.veg)

print("double check date format")
print(head(veg_lt$Date))

veg_lt$Count <- gsub("\\s+", "", veg_lt$Count)

if (any(grepl("\\s", veg_lt$Count))) {
  warning("Some values in 'column' still contain whitespace!")
} else {
  message("All whitespace successfully removed.")
}


## Check for no id plants
sort(unique(veg_lt$PlantCode))
veg_lt <- veg_lt[veg_lt$PlantCode != "UNKNOWN",]
veg_lt$PlantCode[is.na(veg_lt$PlantCode)] <- ""
## veg_lt <- veg_lt[!is.na(veg_lt$Count),] 

## In the long-term data they used the 8 letter code for field plant ID. 
## This causes some issue later on in specimen prep.
## Match it to the 6 letter code used in 2022-2024 data.

veg_lt <- veg_lt %>% 
  mutate(PlantCode = str_replace(PlantCode, "^(.{3}).(.{3}).", "\\1\\2" ))

# veg_lt$PlantCode[veg_lt$PlantCode == 
#                        "DELNUT"] <- "DELMEN"
# veg_lt$PlantCode[veg_lt$PlantCode == 
#                    "PHAHAH"] <- "PHAHAS"
# veg_lt$PlantCode[veg_lt$PlantCode == 
#                    "ERIALF"] <- "ERIALI"
# veg_lt$PlantCode[veg_lt$PlantGenusSpecies == "Sedum oreganum"] <- "SEDUOREG"
# 
# veg_lt$PlantCode[veg_lt$PlantCode == 
#                    "SEDOREE"] <- "SEDORE"
# 
# ## veg_lt <- veg_lt[!grepl("SPX$", veg_lt$PlantCode), ]
# 
# veg_lt$PlantCode[veg_lt$PlantCode == 
#                    "MIMNOG"] <- "MIMMOS"
# 
# veg_lt$PlantCode[veg_lt$PlantCode == 
#                    "CLASIB"] <- "MONSIB"
# 
# veg_lt$PlantCode[veg_lt$PlantCode == 
#                    "MYCMUR"] <- "LACMUR"
# 
# veg_lt$PlantCode[veg_lt$PlantCode == 
#                    "TOXVEN"] <- "ZIGVEN"
# 
# veg_lt$PlantCode[veg_lt$PlantCode == 
#                    "DELNUT"] <- "DELMEN"
 
veg.data <- veg.data %>% 
  select(-X, -PlantFamily)
cols_to_keep <- colnames(veg.data)

veg_lt <- veg_lt %>% 
  select(all_of(cols_to_keep)) 

## Save the cleaned long-term data
save(veg_lt, file = "pugent-prairie/data/veg_lt.Rdata")
write.csv(veg_lt, file="pugent-prairie/data/veg_lt.csv", row.names=FALSE)


