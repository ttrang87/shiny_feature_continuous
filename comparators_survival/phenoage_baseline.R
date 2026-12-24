# Clinical PhenoAge (Levine et al., 2018), the paper's Model 1.
# Published rounded Table S1 weights; gamma from Supplement 1, page 2.
# https://cdn.aging-us.com/article/101414/supplementary/SD1/0/aging-v10i4-101414-supplementary-material-SD1.pdf
# Inputs must be unscaled clinical measurements in the units below.
# This applies the published equation; it does not refit its development model
# or reproduce the original paper's selected participants/mortality release.

phenoage_weights <- c(
  LBDSALSI = -0.0336,  # albumin, g/L
  LBDSCRSI = 0.0095,   # creatinine, umol/L
  LBDSGLSI = 0.1953,   # serum glucose, mmol/L
  LBXCRP = 0.0954,     # natural log of CRP in mg/dL
  LBXLYPCT = -0.0120,  # lymphocytes, percent (not fraction)
  LBXMCVSI = 0.0268,   # MCV, fL
  LBXRDW = 0.3306,     # RDW, percent
  LBXSAPSI = 0.0019,   # total alkaline phosphatase, U/L
  LBXWBCSI = 0.0554,   # WBC, 1000 cells/uL
  RIDAGEYR = 0.0804    # chronological age, years
)

levine_age_from_log_hazard <- function(log_hazard) {
  141.50225 + (log(0.00553) + log_hazard) / 0.090165
}

calculate_clinical_phenoage <- function(data) {
  required <- names(phenoage_weights)
  absent <- setdiff(required, names(data))
  if (length(absent)) stop("Clinical PhenoAge needs these columns: ", paste(absent, collapse = ", "))
  nonnumeric <- required[!vapply(data[, required, drop = FALSE], is.numeric, logical(1))]
  if (length(nonnumeric)) stop("Clinical measurements must be numeric: ", paste(nonnumeric, collapse = ", "))
  x <- as.matrix(data[, required, drop = FALSE])
  finite <- rowSums(!is.finite(x)) == 0L
  valid <- finite & is.finite(data$LBXCRP) & data$LBXCRP > 0
  age <- rep(NA_real_, nrow(data))
  mortality_score <- rep(NA_real_, nrow(data))
  reason <- rep("", nrow(data))
  reason[!finite] <- "Missing or non-finite formula input"
  reason[finite & !valid] <- "CRP must be positive (mg/dL)"
  if (any(valid)) {
    x <- x[valid, , drop = FALSE]
    x[, "LBXCRP"] <- log(x[, "LBXCRP"])
    xb <- -19.9067 + drop(x %*% phenoage_weights)
    mortality_score[valid] <- xb
    gamma <- 0.0076927
    # log cumulative hazard avoids cancellation in log(1 - mortality risk).
    log_hazard <- xb + log(expm1(120 * gamma) / gamma)
    age[valid] <- levine_age_from_log_hazard(log_hazard)
  }
  data.frame(Clinical_PhenoAge = age, Clinical_MortalityScore = mortality_score,
             Formula_Valid = valid, Formula_Note = reason,
             stringsAsFactors = FALSE)
}

