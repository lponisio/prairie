add.to.data <- function(sp.ids, spec.dat, output_dir) {
  ids <- dplyr::bind_rows(lapply(sp.ids, function(rec) {
    if (!length(rec$temp.id)) return(NULL)
    as.data.frame(rec, stringsAsFactors=FALSE)
  }), .id="Element")
  repeated <- function(x) duplicated(x) | duplicated(x, fromLast=TRUE)
  raw.id <- trimws(as.character(spec.dat$UniqueID))
  primary.ids <- raw.id[is.na(spec.dat$DuplicateOfSpecimenRow)]
  ambiguous <- raw.id %in% primary.ids[repeated(primary.ids)] | is.na(raw.id) | raw.id == ""
  write.csv(spec.dat[ambiguous | repeated(raw.id), ], file.path(output_dir, "repeated_or_missing_raw_ids.csv"), row.names=FALSE)
  if (!nrow(ids)) return(spec.dat)
  ids$temp.id <- trimws(as.character(ids$temp.id))
  idx <- match(raw.id, ids$temp.id)
  ok <- !ambiguous & !is.na(idx) & !raw.id %in% ids$temp.id[repeated(ids$temp.id)]
  write.csv(ids[!ids$temp.id %in% raw.id | ids$temp.id %in% raw.id[ambiguous] |
                repeated(ids$temp.id), ], file.path(output_dir, "unapplied_ids.csv"), row.names=FALSE)
  fields <- setdiff(names(ids), c("temp.id", "Element"))
  conflicts <- list()
  for (field in intersect(fields,names(spec.dat))) {
    old <- as.character(spec.dat[[field]])
    new <- as.character(ids[[field]][idx])
    clash <- which(ok & !is.na(old) & nzchar(old) & !is.na(new) & nzchar(new) & old != new)
    if (length(clash)) conflicts[[field]] <- data.frame(SpecimenRow=spec.dat$SpecimenRow[clash],
      UniqueID=raw.id[clash],Field=field,RawValue=old[clash],AssignedValue=new[clash])
  }
  empty <- data.frame(SpecimenRow=integer(),UniqueID=character(),Field=character(),
                      RawValue=character(),AssignedValue=character())
  review <- dplyr::bind_rows(c(list(empty),conflicts))
  write.csv(review,file.path(output_dir,"conflicting_raw_determinations.csv"),row.names=FALSE)
  ok <- ok & !spec.dat$SpecimenRow %in% review$SpecimenRow
  for (field in fields) {
    if (!field %in% names(spec.dat)) spec.dat[[field]] <- NA_character_
    supplied <- ok & !is.na(ids[[field]][idx]) & nzchar(trimws(ids[[field]][idx]))
    spec.dat[[field]][supplied] <- ids[[field]][idx[supplied]]
  }
  spec.dat
}
