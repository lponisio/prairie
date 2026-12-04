## Community functional diversity.

## Match trait names to sampled taxa and check trait values.
prep.bee.traits <- function(traits, sampled.names, lut) {
  traits <- traits %>%
    mutate(GenusSpecies = replace_from_taxonomy(GenusSpecies, "Animalia", lut)) %>%
    filter(GenusSpecies != "", GenusSpecies %in% sampled.names) %>%
    distinct()
  if (anyDuplicated(traits$GenusSpecies)) stop("Conflicting trait rows for a species")
  for (k in c("MeanITD","d")) {
    value <- suppressWarnings(as.numeric(as.character(traits[[k]])))
    if (any(!is.na(traits[[k]]) & !is.finite(value))) stop("Invalid numeric trait in ",k)
    traits[[k]] <- value
  }
  traits
}

## A community matrix with explicit rows for sampled communities, including
## those without bees or without taxa represented in the trait data.
make.comm.matrix <- function(spec, events, keys, taxa, suffix, coverage=TRUE) {
  groups <- events %>% distinct(across(all_of(keys))) %>%
    arrange(across(all_of(keys))) %>%
    mutate(commID=paste0(suffix, '.', row_number()))
  counts <- spec %>% select(all_of(keys), GenusSpecies) %>%
    left_join(groups, by=keys, relationship='many-to-one')
  a <- with(counts, table(factor(commID, levels=groups$commID),
                          factor(GenusSpecies, levels=taxa)))
  a <- matrix(as.numeric(a), nrow=nrow(groups), ncol=length(taxa),
              dimnames=list(groups$commID, taxa))
  if (!coverage) return(list(groups=groups, a=a))
  coverage <- counts %>% group_by(commID) %>% summarise(
    BeeAbundance=n(),
    BeeIdentifiedAbundance=sum(!is.na(GenusSpecies) & GenusSpecies != ''),
    BeeIdentifiedRichness=n_distinct(GenusSpecies[!is.na(GenusSpecies) &
                                                   GenusSpecies != '']),
    .groups='drop')
  groups <- groups %>% left_join(coverage, by='commID') %>%
    mutate(across(c(BeeAbundance, BeeIdentifiedAbundance,
                    BeeIdentifiedRichness), ~replace_na(.x, 0)),
           BeeTraitAbundance=as.numeric(rowSums(a)),
           BeeTraitRichness=as.numeric(rowSums(a > 0)),
           BeeTraitCoverage=if_else(BeeAbundance > 0,
                                    BeeTraitAbundance/BeeAbundance, NA_real_))
  list(groups=groups, a=a)
}

calc.community.fd <- function(traits, weights, a, w.abun=TRUE, corr="cailliez") {
  a <- as.matrix(a[, rownames(traits), drop=FALSE])
  fd <- data.frame(commID=rownames(a), BeeFDis=rep(NA_real_, nrow(a)),
                   BeeFEve=rep(NA_real_, nrow(a)), BeeFDiv=rep(NA_real_, nrow(a)))
  keep <- rowSums(a) > 0
  if (!any(keep) || nrow(traits) < 2L) return(fd)
  present.a <- a[keep, , drop=FALSE]

  ## Gower range-standardizes ITD and treats categorical traits as nominal.
  ## Missing traits are omitted pairwise, not coded as a new category.
  trait.dist <- FD::gowdis(traits, w=weights)
  if (anyNA(trait.dist)) {
    bad <- which(is.na(as.matrix(trait.dist)), arr.ind=TRUE)
    stop('No comparable traits for some species pairs: ',
         paste(head(rownames(traits)[bad[,1]], 10), collapse=', '),
         '. Review the trait data rather than assigning arbitrary distances.')
  }
  if (all(trait.dist == 0)) {
    fd$BeeFDis[keep] <- 0
  } else if (nrow(traits) == 2L) {
    # One-dimensional ordination for a two-species pool.
    delta <- as.numeric(trait.dist)
    p <- present.a[,1] / rowSums(present.a)
    fd$BeeFDis[keep] <- 2*p*(1-p)*delta
  } else {
    ## dbFD uses a single regional ordination based on the round matrix.
    ## Its default m="max"
    ## selects the number of axes for FRic and FDiv from community richness.
    ## FRic must be enabled to calculate FDiv, but need not be exported.
    calc.hull <- any(rowSums(present.a > 0) >= 3)
    fit <- FD::dbFD(trait.dist, a=present.a, w.abun=w.abun,
                    corr=corr, m='min', calc.FRic=calc.hull, calc.FDiv=calc.hull,
                    calc.CWM=FALSE, print.pco=TRUE)
    fd$BeeFDis[keep] <- unname(fit$FDis)
    fd$BeeFEve[keep] <- unname(fit$FEve)
    if (!is.null(fit$FDiv)) fd$BeeFDiv[keep] <- unname(fit$FDiv)
  }
  fd <- fd %>% mutate(across(c(BeeFDis, BeeFEve, BeeFDiv),
                             ~replace(.x, !is.finite(.x), NA_real_)))
  richness <- rowSums(a > 0)
  fd$BeeFDis[richness < 2] <- NA_real_
  fd$BeeFEve[richness < 3] <- NA_real_
  fd$BeeFDiv[richness < 3] <- NA_real_
  fd
}

## Join round-level diversity and trait coverage to the specimen data.
add.community.traits <- function(spec.net, community, keys, suffix, fd) {
  groups <- community$groups %>%
    select(all_of(keys), commID, BeeTraitAbundance, BeeTraitRichness, BeeTraitCoverage)
  metrics <- left_join(groups, fd, by="commID", relationship="one-to-one") %>%
    select(-commID) %>%
    rename_with(~paste0(.x, suffix), -all_of(keys))
  left_join(spec.net, metrics, by=keys, relationship="many-to-one")
}
