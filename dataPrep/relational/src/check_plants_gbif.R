# ============================================================
# GBIF backbone check for PLANTS + write a CSV of the matches
#   - uses your `plants` character vector (can include "")
#   - queries GBIF once per *unique* name (fast)
#   - reattaches results using verbatim_index (no row-order assumptions)
#   - writes a clean matches table (no duplicate/extra columns)
# ============================================================

# ----------------------------
# Helpers
# ----------------------------
norm_chr <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x)] <- ""
  x
}

pick_col <- function(df, candidates) {
  hit <- intersect(candidates, names(df))
  if (length(hit) == 0) NA_character_ else hit[1]
}

infer_rank <- function(x) {
  x <- norm_chr(x)
  # treat sp./spp. as GENUS queries
  if (str_detect(x, regex("\\bsp\\.?\\b|\\bspp\\.?\\b", ignore_case = TRUE))) return("GENUS")
  n_tok <- str_count(x, "\\S+")  # number of tokens
  if (n_tok <= 1) return("GENUS")
  if (n_tok == 2) return("SPECIES")
  # conservative: 3+ tokens -> SUBSPECIES (covers trinomials)
  return("SUBSPECIES")
}


first_nonempty <- function(x) {
  x <- norm_chr(x)
  x <- x[x != ""]
  if (length(x) == 0) "" else x[1]
}


# ----------------------------
# 1) Build query table from `plants`
# ----------------------------
plants <- norm_chr(plants)
name_data <- tibble(scientificName = plants) %>%
  filter(scientificName != "") %>%
  distinct(scientificName) %>%
  mutate(
    query_rank = vapply(scientificName, infer_rank, character(1)),
    rank       = query_rank,
    kingdom    = "Plantae"
  )

# ----------------------------
# 2) Run GBIF backbone checklist (fast)
# ----------------------------
gbif_raw <- rgbif::name_backbone_checklist(
  name_data %>% select(scientificName, rank, kingdom),
  sleep = 0,
  bucket_size = 300,
  verbose = FALSE
)

# ----------------------------
# 3) Reattach query_name/query_rank robustly using verbatim_index
# ----------------------------
vidx_col <- pick_col(gbif_raw, c("verbatim_index", "verbatimIndex"))
if (!is.na(vidx_col)) {
  idx <- gbif_raw[[vidx_col]]
  ok  <- !is.na(idx) & idx >= 1 & idx <= nrow(name_data)

  gbif_raw$query_name <- ""
  gbif_raw$query_rank <- ""
  gbif_raw$query_name[ok] <- name_data$scientificName[idx[ok]]
  gbif_raw$query_rank[ok] <- name_data$query_rank[idx[ok]]
} else {
  # fallback: assume returned in input order
  gbif_raw$query_name <- name_data$scientificName
  gbif_raw$query_rank <- name_data$query_rank
}

# ----------------------------
# 4) Make a clean matches table + write CSV
# ----------------------------
author_col <- pick_col(gbif_raw, c("scientificNameAuthorship", "authorship"))

matches <- gbif_raw %>%
  transmute(
    query_name = norm_chr(query_name),
    query_rank = norm_chr(query_rank),

    matchType  = norm_chr(matchType),
    confidence = suppressWarnings(as.numeric(confidence)),

    scientificName = if ("scientificName" %in% names(gbif_raw)) norm_chr(scientificName) else "",
    canonicalName  = if ("canonicalName"  %in% names(gbif_raw)) norm_chr(canonicalName)  else "",
    gbif_rank      = if ("rank"           %in% names(gbif_raw)) norm_chr(rank)           else "",
    status         = if ("status"         %in% names(gbif_raw)) norm_chr(status)         else "",

    authorship     = if (!is.na(author_col)) norm_chr(.data[[author_col]]) else "",

    usageKey          = if ("usageKey"          %in% names(gbif_raw)) gbif_raw$usageKey          else NA_integer_,
    acceptedUsageKey  = if ("acceptedUsageKey"  %in% names(gbif_raw)) gbif_raw$acceptedUsageKey  else NA_integer_,

    kingdom = if ("kingdom" %in% names(gbif_raw)) norm_chr(kingdom) else "",
    phylum  = if ("phylum"  %in% names(gbif_raw)) norm_chr(phylum)  else "",
    class   = if ("class"   %in% names(gbif_raw)) norm_chr(class)   else "",
    order   = if ("order"   %in% names(gbif_raw)) norm_chr(order)   else "",
    family  = if ("family"  %in% names(gbif_raw)) norm_chr(family)  else "",
    genus   = if ("genus"   %in% names(gbif_raw)) norm_chr(genus)   else "",
    species = if ("species" %in% names(gbif_raw)) norm_chr(species) else ""
  ) %>%
  arrange(query_name)

# Write CSV
write_csv(matches,
          file="pugent_saved/data/cleaning/gbif_plant_backbone_matches.csv")

# ----------------------------
# 0) Read GBIF output + build a PlantFamily lookup
# ----------------------------

gbif_plants <- matches %>%
  mutate(
    query_name     = norm_chr(query_name),
    canonicalName  = norm_chr(canonicalName),
    family         = norm_chr(family)
  )

# Make a robust key table (so you can match either the queried name or the canonical name)
plant_family_lut <- bind_rows(
  gbif_plants %>% transmute(key = query_name,    PlantFamily = family),
  gbif_plants %>% transmute(key = canonicalName, PlantFamily = family)
) %>%
  mutate(key = norm_chr(key)) %>%
  filter(key != "") %>%
  group_by(key) %>%
  summarise(PlantFamily = first_nonempty(PlantFamily), .groups = "drop")

# ----------------------------
# 1) Match PlantFamily back to your `plants` object
#    Works if `plants` is either:
#      (A) a character vector of plant names, OR
#      (B) a data.frame/tibble with a plant-name column
# ----------------------------

if (!is.data.frame(plant.keys)) {
  # (A) plants is a character vector
  plant.keys <- tibble(PlantGenusSpecies = plant.keys) %>%
    mutate(PlantGenusSpecies = norm_chr(PlantGenusSpecies)) %>%
    select(-any_of("PlantFamily")) %>% 
    left_join(plant_family_lut, by = c("PlantGenusSpecies" = "key")) %>%
    mutate(PlantFamily = norm_chr(PlantFamily))

} else {
  # (B) plant.keys is a data.frame/tibble
  plant_col <- intersect(c("PlantGenusSpecies", "PlantGenus", "PlantName", "scientificName", "name"), names(plant.keys))
  if (length(plant_col) == 0) stop("Couldn't find a plant-name column in `plant.keys`. Add/rename one of: PlantGenusSpecies, PlantName, scientificName, name.")
  plant_col <- plant_col[1]

  plant.keys <- plant.keys %>%
    select(-any_of("PlantFamily")) %>% 
    mutate(.plant_key = norm_chr(.data[[plant_col]])) %>%
    left_join(plant_family_lut, by = c(".plant_key" = "key")) %>%
    mutate(PlantFamily = norm_chr(PlantFamily)) %>%
    select(-.plant_key)
}

