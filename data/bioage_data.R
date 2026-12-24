is_bioage_data <- function(data) {
  all(c("sampleID", "year", "age", "gender", "race", "time", "status") %in% names(data))
}

has_bioage_ids <- function(data) {
  all(c("sampleID", "age") %in% names(data))
}

evaluation_metadata <- function(data) {
  fields <- c("SEQN", "cycle", "death_within_10_years")
  if (has_bioage_ids(data)) {
    fields <- c(fields, "sampleID", "year", "gender", "race", "pregnant",
                "followup_months", "death_event")
  }
  if (is_bioage_data(data)) {
    fields <- c(fields, "sampleID", "year", "wave", "gender", "race", "ethnicity",
                "time", "status", "permth_int", "eligstat", "ucod_leading",
                "diabetes", "hyperten", "kdm0", "phenoage0",
                "kdm_advance0", "phenoage_advance0", "published_phenoage")
  }
  intersect(fields, names(data))
}

bioage_clinical_fields <- c(
  LBDSALSI = "albumin_gL", LBDSCRSI = "creat_umol",
  LBDSGLSI = "glucose_mmol", LBXCRP = "crp",
  LBXLYPCT = "lymph", LBXMCVSI = "mcv", LBXRDW = "rdw",
  LBXSAPSI = "alp", LBXWBCSI = "wbc", RIDAGEYR = "age"
)

# Existing modified PhenoAge set (12 measurements); age is added by BioAge.
bioage_phenoage_markers <- c("albumin_gL", "alp", "lncrp", "totchol",
  "lncreat_umol", "hba1c", "sbp", "bun", "uap", "lymph", "mcv", "wbc")
