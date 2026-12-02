source("pugent-prairie/dataPrep/src/misc.R")
source("pugent-prairie/dataPrep/src/cleaning.R")

# Create a folder for data
save.dir <- "pugent-prairie/data"
if(!dir.exists(save.dir)) {
  dir.create(save.dir, showWarnings = FALSE)
}
library(dplyr)
library(tidyr)
library(stringr)
library(readr)
library(rgbif)

# ----------------------------
# Helpers
# ----------------------------
norm_chr <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x)] <- ""
  x
}

append_note <- function(notes, msg) {
  notes <- norm_chr(notes)
  msg   <- norm_chr(msg)
  out <- ifelse(msg == "", notes,
                ifelse(notes == "", msg, paste0(notes, "; ", msg)))
  out
}

# Convert adjectival family labels ending in "id" -> "...idae"
# e.g., "Bombyliid" -> "Bombyliidae"
id_to_family <- function(x) {
  stem <- sub("id$", "", tolower(x))
  paste0(toupper(substr(stem, 1, 1)), substr(stem, 2, nchar(stem)), "idae")
}

# Parse canonicalName into Genus/Species/SubSpecies (very conservative)
# Returns a data.frame with columns genus, species, subspecies ("" if absent)
parse_canonical <- function(canon) {
  canon <- norm_chr(canon)
  ok <- str_detect(canon, "^[A-Za-z][A-Za-z0-9_-]*($|\\s)")
  genus <- species <- subspecies <- rep("", length(canon))
  
  toks <- strsplit(canon, "\\s+")
  for (i in seq_along(toks)) {
    t <- toks[[i]]
    if (!ok[i] || length(t) == 0) next
    genus[i] <- t[1]
    if (length(t) >= 2) species[i] <- t[2]
    if (length(t) >= 3) subspecies[i] <- t[3]
  }
  data.frame(genus = genus, species = species, subspecies = subspecies, stringsAsFactors = FALSE)
}

# ----------------------------
# Load + basic formatting
# ----------------------------
#spec_lt <- read_csv("pugent_saved/data/raw/pre_2020/SA02601.csv")
#getwd()
spec_lt <- read_csv("pugent_saved/data/raw/specimens.csv")

# colnames(spec_lt) <- c(
#   "...1", "X", "Site", "Date", 
#   "Year", "SampleRound", "Observer", "Plot",
#   "StartTime", "EndTime", "Minute", "SkyStart", "WindStart",
#   "TempStart", "PPI_Status", "NumInt", "FieldPlantID",
#   "PlantGenusSpecies", "VisSP_Code", "GenusSpecies",
#   "VisSp_Type", "OrigID", "NumVisSp", "Notes"
# )

cols_to_keep <- c(
  "Site", "Date", "Year", "SampleRound", "Time", "Temp", "Hum", "Wind", 
  "PlantCode", "PlantGenusSpecies", "UniqueID", "GenusSpecies"
)


spec_lt <- spec_lt %>%
  select(all_of(cols_to_keep)) %>%
  mutate(
    Date = as.Date(as.character(Date), format = "%Y%m%d"),
    Year = format(Date, "%Y"),
    SubGenus = "",
    Order    = "",
    Family   = "",
    Author   = ""   # will be filled by GBIF for EXACT/VARIANT (and FUZZY if you want)
  )

print(head(spec_lt$Date))
date.format.spec <-  "%m/%d/%y"
print(date.format.spec)

spec_lt$Year <- format(spec_lt$Date, "%Y")
spec_lt$Date <- format(spec_lt$Date, date.format.spec)

# Normalize key name fields
spec_lt$PlantGenusSpecies <- norm_chr(spec_lt$PlantGenusSpecies)
spec_lt$GenusSpecies      <- norm_chr(spec_lt$GenusSpecies)
#spec_lt$Notes             <- norm_chr(spec_lt$Notes)


write.csv(sort(unique(spec_lt$GenusSpecies)),
          file="pugent_saved/data/cleaning/susan_original_sp.csv")

# ============================================================
# Deep cleaning (pre-GBIF)
# ============================================================

# --------------------------
# 1) Extract parenthetical subgenus and standardize "sp" -> "sp."
# --------------------------
subg_pat <- "^\\s*([A-Za-z][A-Za-z0-9_-]*)\\s*\\(([^)]+)\\)\\s+(.*)\\s*$"
has_subg <- grepl(subg_pat, spec_lt$GenusSpecies, perl = TRUE)

spec_lt$SubGenus[has_subg] <- trimws(gsub(subg_pat, "\\2", spec_lt$GenusSpecies[has_subg], perl = TRUE))
spec_lt$GenusSpecies[has_subg] <- trimws(gsub(subg_pat, "\\1 \\3", spec_lt$GenusSpecies[has_subg], perl = TRUE))

spec_lt$GenusSpecies <- gsub("\\bsp\\b(?!\\.)", "sp.", spec_lt$GenusSpecies,
                             ignore.case = TRUE, perl = TRUE)
spec_lt$GenusSpecies <- gsub("\\s+", " ", spec_lt$GenusSpecies, perl = TRUE)

# --------------------------
# 2) Split into Genus + Species (keep remainder)
# --------------------------
spec_lt <- spec_lt %>%
  separate(
    GenusSpecies,
    into   = c("Genus", "Species"),
    sep    = "\\s+",
    remove = FALSE,
    extra  = "merge",
    fill   = "right"
  )

spec_lt$Genus   <- norm_chr(spec_lt$Genus)
spec_lt$Species <- norm_chr(spec_lt$Species)

# Optional SubSpecies column (useful for true trinomials)
if (!("SubSpecies" %in% names(spec_lt))) spec_lt$SubSpecies <- ""

# --------------------------
# 3) Fix known genus misspellings/synonyms
# --------------------------
spell_fix <- c(
  ceratyna     = "Ceratina",
  xeromelecta  = "Brachymelecta",
  aristelis    = "Eristalis",
  tehthredinid = "Tenthredinid",
  myrmecine    = "Myrmecinae",
  caliphoridae = "Calliphoridae"
)

g_lc <- tolower(spec_lt$Genus)
idx_spell <- g_lc %in% names(spell_fix)
spec_lt$Genus[idx_spell] <- unname(spell_fix[g_lc[idx_spell]])

# --------------------------
# 4) Dialictus/Evylaeus are Lasioglossum subgenera
# --------------------------
sub_map <- c(dialictus = "Dialictus", evylaeus = "Evylaeus")
g_lc <- tolower(spec_lt$Genus)
idx_sub <- g_lc %in% names(sub_map)
spec_lt$SubGenus[idx_sub & spec_lt$SubGenus == ""] <- unname(sub_map[g_lc[idx_sub & spec_lt$SubGenus == ""]])
spec_lt$Genus[idx_sub] <- "Lasioglossum"

# --------------------------
# 5) Hard-stop placeholders where first token isn't a genus
# --------------------------
g_lc <- tolower(spec_lt$Genus)
idx_missing_genus <- g_lc %in% c("genus", "sp", "sp.", "spp", "spp.")
spec_lt$Genus[idx_missing_genus]        <- ""
spec_lt$Species[idx_missing_genus]      <- ""
spec_lt$GenusSpecies[idx_missing_genus] <- ""

# --------------------------
# 6) Order-ish placeholders in the Genus slot -> set Order; blank Genus/Species
# --------------------------
order_from_genus <- c(
  diptera     = "Diptera",
  fly         = "Diptera",
  beetle      = "Coleoptera",
  dermestid   = "Coleoptera",
  hemiptera   = "Hemiptera",
  moth        = "Lepidoptera",
  micromoth   = "Lepidoptera",
  lepidoptera = "Lepidoptera",
  wasp        = "Hymenoptera",
  vespid      = "Hymenoptera",
  hymenoptera = "Hymenoptera",
  hymenoptora = "Hymenoptera" # misspelling in data
)

g_lc <- tolower(spec_lt$Genus)
idx_order_placeholder <- g_lc %in% names(order_from_genus)

spec_lt$Order[idx_order_placeholder & spec_lt$Order == ""] <-
  unname(order_from_genus[g_lc[idx_order_placeholder]])

spec_lt$Genus[idx_order_placeholder]   <- ""
spec_lt$Species[idx_order_placeholder] <- ""

# --------------------------
# 7) Family names ending with "dae" (e.g., Vespidae) -> Family; blank Genus/Species
# --------------------------
g_lc <- tolower(spec_lt$Genus)
idx_dae <- g_lc != "" & str_detect(g_lc, "dae$")

spec_lt$Family[idx_dae & spec_lt$Family == ""] <- spec_lt$Genus[idx_dae]
spec_lt$Order[idx_dae & g_lc == "vespidae" & spec_lt$Order == ""] <- "Hymenoptera"

spec_lt$Genus[idx_dae]   <- ""
spec_lt$Species[idx_dae] <- ""

# --------------------------
# 8) Adjectival family labels ending with "id" (Bombyliid, Syrphid, etc.)
#    -> Family; infer Order when you can; blank Genus/Species
# --------------------------
g_raw <- spec_lt$Genus
g_lc  <- tolower(g_raw)
idx_id <- g_lc != "" & str_detect(g_lc, "id$")

spec_lt$Family[idx_id & spec_lt$Family == ""] <- id_to_family(g_raw[idx_id])

id_order_map <- c(
  # Orthoptera
  acridid       = "Orthoptera",
  # Diptera
  bombyliid     = "Diptera",
  asilid        = "Diptera",
  calliphorid   = "Diptera",
  ceratopogonid = "Diptera",
  conopid       = "Diptera",
  culicid       = "Diptera",
  dolichopodid  = "Diptera",
  empidid       = "Diptera",
  mycetophilid  = "Diptera",
  syrphid       = "Diptera",
  tabanid       = "Diptera",
  tachinid      = "Diptera",
  tephritid     = "Diptera",
  # Hymenoptera
  braconid      = "Hymenoptera",
  chrysidid     = "Hymenoptera",
  ichneumonid   = "Hymenoptera",
  pompilid      = "Hymenoptera",
  tenthredinid  = "Hymenoptera",
  # Hemiptera
  anthocorid    = "Hemiptera",
  cercopid      = "Hemiptera",
  cicadid       = "Hemiptera",
  coreid        = "Hemiptera",
  mirid         = "Hemiptera",
  pentatomid    = "Hemiptera",
  # Coleoptera
  bruchid       = "Coleoptera",
  cantharid     = "Coleoptera",
  coccinellid   = "Coleoptera",
  curculionid   = "Coleoptera",
  elaterid      = "Coleoptera",
  nitidulid     = "Coleoptera",
  # Lepidoptera
  geometrid     = "Lepidoptera",
  noctuid       = "Lepidoptera",
  pyralid       = "Lepidoptera"
)

o_new <- unname(id_order_map[g_lc])
idx_ord <- !is.na(o_new) & spec_lt$Order == ""
spec_lt$Order[idx_ord] <- o_new[idx_ord]

spec_lt$Genus[idx_id]   <- ""
spec_lt$Species[idx_id] <- ""

# --------------------------
# 9) Other non-genus IDs to blank
# --------------------------
bad_genus_ids <- c("na", "n/a", "unknown", "lbb-lupinus", "lbb",
                   "parasitic", "parasitid", "insect", "aphid")

g_lc <- tolower(spec_lt$Genus)
idx_bad <- g_lc %in% bad_genus_ids
spec_lt$Genus[idx_bad]   <- ""
spec_lt$Species[idx_bad] <- ""

# --------------------------
# 10) Species junk cleanup + genus-only guard
# --------------------------
s_lc <- tolower(spec_lt$Species)
spec_lt$Species[s_lc %in% c("genus","16-1","16-2","with","misc")] <- ""
spec_lt$Species[str_detect(spec_lt$Species, "^\\(")] <- ""
spec_lt$Species[spec_lt$Genus == ""] <- ""

# --------------------------
# 11) Rebuild GenusSpecies from Genus + Species
# --------------------------
spec_lt$GenusSpecies <- ifelse(
  spec_lt$Genus == "",
  "",
  str_trim(paste(spec_lt$Genus, spec_lt$Species))
)

# ============================================================
# Pre-GBIF standardization: morphospp formatting + genus-only fallback
# ============================================================

spec_lt$Genus   <- norm_chr(spec_lt$Genus)
spec_lt$Species <- norm_chr(spec_lt$Species)

g_lc <- tolower(spec_lt$Genus)

# A) Detect "sp" anywhere in Species and extract morpho text AFTER it
has_sp_any <- str_detect(spec_lt$Species, regex("\\bsp\\.?\\b", ignore_case = TRUE))

morpho_raw <- ifelse(
  has_sp_any,
  str_trim(str_replace(spec_lt$Species, regex(".*\\bsp\\.?\\b\\s*", ignore_case = TRUE), "")),
  ""
)

# B) Osmia descriptors missing "sp." should become morphospp
is_osmia_desc <- (g_lc == "osmia") & (spec_lt$Species != "") & !has_sp_any
morpho_raw[is_osmia_desc] <- spec_lt$Species[is_osmia_desc]

# Drop meaningless leading single-token "M" (Lasioglossum M sp. 17-1; Osmia M small)
morpho_raw <- str_replace(morpho_raw, regex("^m\\b\\s*", ignore_case = TRUE), "")

# C) Hyphenate morpho phrase into one token
morpho_id <- morpho_raw %>%
  str_replace_all("\\s+", "-") %>%
  str_replace_all("[()]", "") %>%
  str_replace_all("[^A-Za-z0-9-]", "-") %>%
  str_replace_all("-+", "-") %>%
  str_replace_all("(^-|-$)", "")

# D) Write back Species for morphospp rows:
#    - if "sp." present but no morpho id => Species=""
#    - else => "sp. <morpho_id>"
idx_morpho <- has_sp_any | is_osmia_desc
spec_lt$Species[idx_morpho] <- ifelse(
  morpho_id[idx_morpho] == "",
  "",
  paste0("sp. ", morpho_id[idx_morpho])
)

# E) If Species is not sp. and is ONLY junk descriptors (no clear
# morphospecies), drop to genus-only
junk_tokens <- c(
  "unknown","hairy","male","female","imm","immature","adult","larva","nymph",
  "queen","worker","winged",
  "large","larger","big","huge","small","tiny","med","medium",
  "black","brown","red","yellow","green","dark","light","mid", "(Hemihalictus series)"
)

is_nonsp  <- spec_lt$Species != "" & !str_detect(spec_lt$Species, regex("^sp\\.", ignore_case = TRUE))
has_digit <- str_detect(spec_lt$Species, "\\d")

tok_list <- strsplit(tolower(spec_lt$Species), "\\s+")
all_junk <- vapply(tok_list, function(toks) {
  toks <- toks[toks != ""]
  length(toks) > 0 && all(toks %in% junk_tokens)
}, logical(1))

drop_to_genus <- is_nonsp & !has_digit & all_junk
spec_lt$Species[drop_to_genus] <- ""

# F) If Species has 2 words (and isn't sp.), treat as Species + SubSpecies
spec_lt$SubSpecies <- norm_chr(spec_lt$SubSpecies)
two_word <- spec_lt$Species != "" &
  !str_detect(spec_lt$Species, regex("^sp\\.", ignore_case = TRUE)) &
  str_detect(spec_lt$Species, "\\s+")

if (any(two_word)) {
  parts <- str_split(spec_lt$Species[two_word], "\\s+", simplify = TRUE)
  spec_lt$Species[two_word]    <- parts[, 1]
  spec_lt$SubSpecies[two_word] <- parts[, 2]
}

# G) Rebuild GenusSpecies
spec_lt$GenusSpecies <- ifelse(
  spec_lt$Genus == "",
  "",
  ifelse(spec_lt$Species == "", spec_lt$Genus,
         str_trim(paste(spec_lt$Genus, spec_lt$Species, spec_lt$SubSpecies)))
)

# ============================================================
# GBIF backbone check (fast + fills existing columns only)
# ============================================================

# ----------------------------
# 12) Build GBIF query table:
#     - morphospp ("sp.") => check GENUS only
#     - true binomials/trinomials => check SPECIES/SUBSPECIES
# ----------------------------
spec_lt$.row_id <- seq_len(nrow(spec_lt))  # stable row identifier

is_morpho <- str_detect(spec_lt$Species, regex("^sp\\.", ignore_case = TRUE))

spec_lt <- spec_lt %>%
  mutate(
    gbif_query_rank = case_when(
      Genus == "" ~ "",
      is_morpho | Species == "" ~ "GENUS",
      SubSpecies != "" ~ "SUBSPECIES",
      TRUE ~ "SPECIES"
    ),
    gbif_query_name = case_when(
      gbif_query_rank == "GENUS" ~ Genus,
      gbif_query_rank == "SPECIES" ~ str_trim(paste(Genus, Species)),
      gbif_query_rank == "SUBSPECIES" ~ str_trim(paste(Genus, Species, SubSpecies)),
      TRUE ~ ""
    )
  )

name_data <- spec_lt %>%
  filter(gbif_query_name != "", gbif_query_rank != "") %>%
  distinct(gbif_query_name, gbif_query_rank) %>%
  mutate(
    query_id       = row_number(),
    scientificName = gbif_query_name,
    rank           = gbif_query_rank,
    kingdom        = "Animalia",
    class          = "Insecta"
  )

# Map each row -> query_id
row_to_query <- spec_lt %>%
  select(.row_id, gbif_query_name, gbif_query_rank) %>%
  left_join(name_data %>% select(query_id, gbif_query_name, gbif_query_rank),
            by = c("gbif_query_name", "gbif_query_rank"))

spec_lt <- spec_lt %>%
  left_join(row_to_query %>% select(.row_id, query_id), by = ".row_id")

# ----------------------------
# 13) Run GBIF (IMPORTANT: only on unique names)
#     - speed knobs: sleep=0 and bucket_size
# ----------------------------
gbif_raw <- rgbif::name_backbone_checklist(
  name_data %>% select(scientificName, rank, kingdom, class),
  sleep = 0,          # default is 1 sec between batches; this is usually why it "hangs"
  bucket_size = 300,  # lower this (e.g., 100) if you get HTTP 0 errors
  verbose = FALSE
)

# Reattach query_id by row order (name_backbone_checklist doesn't preserve arbitrary id columns)
gbif_raw$query_id <- name_data$query_id
gbif_raw$query_name <- name_data$scientificName
gbif_raw$query_rank <- name_data$rank

# ----------------------------
# 14) Minimal GBIF table (no duplicate genus/order columns in spec_lt)
# ----------------------------

# Pick the right author/subgenus field names for *your* gbif_raw
author_col  <- intersect(c("scientificNameAuthorship", "authorship"), names(gbif_raw))
author_col  <- if (length(author_col) > 0) author_col[1] else NA_character_

subgenus_col <- intersect(c("subgenus", "subGenus"), names(gbif_raw))
subgenus_col <- if (length(subgenus_col) > 0) subgenus_col[1] else NA_character_

# Build a compact lookup; only keep what we need
gbif_fix <- gbif_raw %>%
  transmute(
    query_id   = query_id,
    query_name = query_name,
    query_rank = query_rank,
    
    matchType  = norm_chr(matchType),
    gbif_rank  = if ("rank" %in% names(gbif_raw)) norm_chr(rank) else "",
    
    canonical  = if ("canonicalName" %in% names(gbif_raw)) norm_chr(canonicalName) else "",
    sciName    = if ("scientificName" %in% names(gbif_raw)) norm_chr(scientificName) else "",
    
    author     = if (!is.na(author_col)) norm_chr(.data[[author_col]]) else "",
    
    gbif_order  = if ("order" %in% names(gbif_raw))  norm_chr(order)  else "",
    gbif_family = if ("family" %in% names(gbif_raw)) norm_chr(family) else "",
    
    gbif_subgenus = if (!is.na(subgenus_col)) norm_chr(.data[[subgenus_col]]) else ""
  )

# ----------------------------
# 15) Apply GBIF results to existing columns only
#     Rules you asked for:
#     - EXACT: fill Order/Family/SubGenus/Author
#     - HIGHERRANK + sciName == "Insecta": blank taxonomy fields, add note
#     - VARIANT: replace name to canonical (Genus/Species/SubSpecies), fill taxonomy + author, add note
# ----------------------------
# Align rows by query_id
m <- match(spec_lt$query_id, gbif_fix$query_id)

mt   <- ifelse(is.na(m), "", gbif_fix$matchType[m])
ord  <- ifelse(is.na(m), "", gbif_fix$gbif_order[m])
fam  <- ifelse(is.na(m), "", gbif_fix$gbif_family[m])
subg <- ifelse(is.na(m), "", gbif_fix$gbif_subgenus[m])
auth <- ifelse(is.na(m), "", gbif_fix$author[m])

canon <- ifelse(is.na(m), "", gbif_fix$canonical[m])
scin  <- ifelse(is.na(m), "", gbif_fix$sciName[m])
qrank <- spec_lt$gbif_query_rank
qname <- spec_lt$gbif_query_name

# Identify cases
is_exact   <- mt == "EXACT"
is_variant <- mt == "VARIANT"
is_insecta_high <- (mt == "HIGHERRANK") & str_to_lower(scin) == "insecta"

# Fill taxonomy for EXACT/VARIANT (and optionally FUZZY if you want)
fill_taxa <- is_exact | is_variant | (mt == "FUZZY")

spec_lt$Order  <- ifelse(spec_lt$Order  == "" & fill_taxa & ord  != "", ord,  spec_lt$Order)
spec_lt$Family <- ifelse(spec_lt$Family == "" & fill_taxa & fam  != "", fam,  spec_lt$Family)
spec_lt$SubGenus <- ifelse(spec_lt$SubGenus == "" & fill_taxa & subg != "", subg, spec_lt$SubGenus)
spec_lt$Author <- ifelse(spec_lt$Author == "" & fill_taxa & auth != "", auth, spec_lt$Author)

# HIGHERRANK->Insecta: blank taxonomy fields, add note (leave Genus/Species intact for manual review)
spec_lt$Order[is_insecta_high]   <- ""
spec_lt$Family[is_insecta_high]  <- ""
spec_lt$SubGenus[is_insecta_high] <- ""
spec_lt$Author[is_insecta_high]  <- ""
spec_lt$Notes[is_insecta_high] <- append_note(
  spec_lt$Notes[is_insecta_high],
  paste0("GBIF HIGHERRANK to Insecta for query='", qname[is_insecta_high], "'")
)

# VARIANT: fix naming to GBIF canonical.
# - If we queried GENUS (morphospp rows), only update Genus (keep "sp. morpho" as-is)
# - If we queried SPECIES/SUBSPECIES, update Genus/Species/SubSpecies from canonicalName
canon_parts <- parse_canonical(canon)

idx_var_genus <- is_variant & qrank == "GENUS"
spec_lt$Genus[idx_var_genus] <- ifelse(canon_parts$genus[idx_var_genus] != "",
                                       canon_parts$genus[idx_var_genus],
                                       spec_lt$Genus[idx_var_genus])

idx_var_sp <- is_variant & qrank %in% c("SPECIES","SUBSPECIES")
spec_lt$Genus[idx_var_sp]     <- ifelse(canon_parts$genus[idx_var_sp] != "", canon_parts$genus[idx_var_sp], spec_lt$Genus[idx_var_sp])
spec_lt$Species[idx_var_sp]   <- ifelse(canon_parts$species[idx_var_sp] != "", canon_parts$species[idx_var_sp], spec_lt$Species[idx_var_sp])
spec_lt$SubSpecies[idx_var_sp] <- ifelse(canon_parts$subspecies[idx_var_sp] != "", canon_parts$subspecies[idx_var_sp], spec_lt$SubSpecies[idx_var_sp])

# Add VARIANT note with old->new
old_name <- ifelse(qrank == "GENUS", spec_lt$gbif_query_name,
                   qname)

new_name <- ifelse(is_variant, canon, "")
spec_lt$Notes[is_variant] <- append_note(
  spec_lt$Notes[is_variant],
  paste0("GBIF VARIANT: '", qname[is_variant], "' -> '", new_name[is_variant], "'")
)

# Rebuild GenusSpecies (don’t disturb morphospp formatting)
spec_lt$GenusSpecies <- ifelse(
  spec_lt$Genus == "",
  "",
  ifelse(spec_lt$Species == "", spec_lt$Genus,
         str_trim(paste(spec_lt$Genus, spec_lt$Species, spec_lt$SubSpecies)))
)

# Optional: drop helper columns used for GBIF querying
# spec_lt <- spec_lt %>% select(-.row_id, -query_id, -gbif_query_rank, -gbif_query_name)

# Quick diagnostics (high signal when something "still isn't filling")
table(gbif_fix$matchType)
gbif_fix %>%
  filter(matchType %in% c("EXACT","VARIANT","FUZZY")) %>%
  summarise(
    n = n(),
    prop_has_order  = mean(gbif_order  != ""),
    prop_has_family = mean(gbif_family != "")
  )

write.csv(spec_lt,
          file="pugent_saved/data/cleaning/susan_sp_check.csv")

## ******************************************************************
## smaller fixes
## ******************************************************************
#
## FIX A MIS IDENTIFIED PLANT
#spec_lt$PlantGenusSpecies[spec_lt$PlantGenusSpecies == 
#                            "Delphinium nuttallianum"] <- "Delphinium menziesii"

#spec_lt$FieldPlantID[spec_lt$FieldPlantID == 
#                       "DELPNUTT"] <- "DELMEN"

## Changes recommended by Linc Best

spec_lt$GenusSpecies[spec_lt$Species == 
                       "edwardsii"] <- "Bombus melanopygus"

spec_lt$Species[spec_lt$Species == 
                  "edwardsii"] <- "melanopygus"


spec_lt$GenusSpecies[spec_lt$Species == 
                       "bifarius"] <- "Bombus vancouverensis"

spec_lt$Species[spec_lt$Species == 
                  "bifarius"] <- "vancouverensis"


## Check for no id plants
unique(spec_lt$PlantGenusSpecies)

#spec_lt$FieldPlantID[spec_lt$FieldPlantID == "UNKNOWN"] <- ""

## In the long-term data they used the 8 letter code for field plant ID. 
## This causes some issue later on in specimen prep.
## Match it to the 6 letter code used in 2022-2024 data.

# spec_lt <- spec_lt %>% 
#   mutate(FieldPlantID = str_replace(FieldPlantID, "^(.{3}).(.{3}).", "\\1\\2" ))
# 
# ## Fix plant ID errors
# spec_lt$FieldPlantID[spec_lt$FieldPlantID == "PHAHAH"] <- "PHAHAS"
# spec_lt$FieldPlantID[spec_lt$FieldPlantID == "ERIALF"] <- "ERIALI"
# spec_lt$FieldPlantID[spec_lt$PlantGenusSpecies == "Sedum oreganum"] <- "SEDOOREG"
# spec_lt$FieldPlantID[spec_lt$FieldPlantID == "SEDOREE"] <- "SEDORE"
# spec_lt$FieldPlantID[spec_lt$FieldPlantID == "MIMNOG"] <- "MIMMOS"
# spec_lt$FieldPlantID[spec_lt$PlantGenusSpecies == "Sedum oreganum"] <- "SEDUOREG"

## Add columns that are missing from the longterm data
# spec_lt$SampleRound <- as.character(spec_lt$SampleRound)
# #spec_lt$StartTime <- as.character(spec_lt$StartTime)
# #spec_lt$EndTime <- as.character(spec_lt$EndTime)
# #spec_lt$FreezerBoxNum <- NA
# #spec_lt$Determiner <- "A. Moldenke"
# #spec_lt$DateDetermined <- ""
# spec_lt$Sex <- ""
# spec_lt$Project <- "MS"
spec_lt$Method <- "Net/Observation"
spec_lt$Guild <- "bee/fly"
spec_lt$Multiplier <- 1
spec_lt$Observer <- "name"
spec_lt$PlantFamily <- "plant"
# spec_lt$WindEnd <- ""
# spec_lt$TempEnd <- ""
# spec_lt$SkyEnd <- ""
# spec_lt$WindStart <- ""
# start_id <- max(spec.data$UniqueID, na.rm = TRUE) + 1
# spec_lt$UniqueID <- seq(from = start_id, by = 1,
#                         length.out = nrow(spec_lt))


## Save the cleaned long-term data
#save(spec_lt, file = "pugent-prairie/data/spec_lt.Rdata")
#write.csv(spec_lt, file="pugent-prairie/data/spec_lt.csv", row.names=FALSE)

## Drop the unique ID column
#spec_lt <- spec_lt %>% select(-UniqueID, -X.1, -X, -Observer, -Multiplier)
## Create a dataframe with the same columns as spec.data
cols_to_keep <- colnames(spec.data)
#cols_to_keep <- colnames(spec_lt)
lt_data <- spec_lt %>% select(all_of(cols_to_keep))

## Create a dataframe with the weather columns only
weather_cols <- c("Site", "Date", "SampleRound", "Time", "Temp",
                  "Hum", "Wind")
lt_weather <- spec_lt %>%  select(all_of(weather_cols))

