# Two mortality comparators only. Original uploaded clinical measurements are
# aligned to the model split; never recover/impute values from bundled NHANES.
mortality_baseline_inputs <- function(data) {
  get_field <- function(candidates, convert = identity) {
    found <- intersect(candidates, names(data))
    if (!length(found)) return(rep(NA_real_, nrow(data)))
    value <- data[[found[1]]]
    if (!is.numeric(value)) stop("Baseline input must be numeric: ", found[1])
    convert(value)
  }
  out <- data.frame(
    age = get_field(c("age", "RIDAGEYR")),
    albumin_gL = get_field(c("albumin_gL", "LBDSALSI")),
    creat_umol = get_field(c("creat_umol", "LBDSCRSI")),
    glucose_mmol = get_field(c("glucose_mmol", "LBDSGLSI")),
    crp = get_field(c("crp", "LBXCRP")),
    lymph = get_field(c("lymph", "LBXLYPCT")),
    mcv = get_field(c("mcv", "LBXMCVSI")),
    rdw = get_field(c("rdw", "LBXRDW")),
    alp = get_field(c("alp", "LBXSAPSI")),
    wbc = get_field(c("wbc", "LBXWBCSI")))
  # Convert only when the destination column is absent, never fill missing cells.
  if (!any(c("albumin_gL","LBDSALSI") %in% names(data))) out$albumin_gL <- get_field("albumin",function(x)x*10)
  if (!any(c("creat_umol","LBDSCRSI") %in% names(data))) out$creat_umol <- get_field("creat",function(x)x*88.4017)
  if (!any(c("glucose_mmol","LBDSGLSI") %in% names(data))) out$glucose_mmol <- get_field("glucose",function(x)x*.0555)
  for (field in c("totchol","hba1c","sbp","bun","uap")) out[[field]] <- get_field(field)
  # These are BioAge's NHANES transformations, not the paper's log(CRP).
  out$lncrp <- if ("lncrp" %in% names(data)) get_field("lncrp") else log1p(out$crp)
  out$lncreat_umol <- if ("lncreat_umol" %in% names(data)) get_field("lncreat_umol") else log1p(out$creat_umol)
  for (pair in list(c("lncrp","crp"),c("lncreat_umol","creat_umol"))) {
    expected <- log1p(out[[pair[2]]])
    both <- is.finite(expected) & is.finite(out[[pair[1]]])
    if (any(abs(out[[pair[1]]][both]-expected[both])>1e-5*(1+abs(expected[both]))))
      stop("Baseline units/transforms disagree: ",pair[1]," must equal log1p(",pair[2],"). Use original unscaled inputs.")
  }
  out
}

baseline_original_rows <- function(current, original) {
  if (is.null(original)) stop("Original uploaded clinical data are unavailable. Re-upload the original file.")
  for (id in intersect(c("sampleID","SEQN"),intersect(names(current),names(original)))) {
    if (anyNA(current[[id]]) || anyNA(original[[id]]) || anyDuplicated(current[[id]]) || anyDuplicated(original[[id]]))
      stop("Baseline alignment needs unique, nonmissing ",id," values.")
    rows <- match(current[[id]],original[[id]])
    if (anyNA(rows)) stop("Some model patients are absent from the original upload.")
    return(original[rows,,drop=FALSE])
  }
  # Without patient IDs, use values only if the complete data are unchanged.
  if (identical(current,original)) return(original)
  stop("Original-unit baseline alignment requires sampleID or SEQN after preprocessing.")
}

baseline_result <- function(train_risk,test_risk,train_y,test_y,test_age) {
  if (any(!is.finite(train_risk)) || any(!is.finite(test_risk))) stop("Baseline produced non-finite mortality scores; no rows were removed.")
  grouping <- survival_risk_clusters(exp(train_risk),exp(test_risk),test_y)
  c(list(risk=test_risk,train_risk=train_risk,
    train_n=nrow(train_y),test_n=nrow(test_y),
    cindex=rsf_cindex(test_y,test_risk),
    group_metrics=rsf_group_metrics(test_y,test_risk,test_age)),grouping)
}

calculate_mortality_baselines <- function(train,test,time_col,event_col,time_unit="Months") {
  if (!requireNamespace("BioAge",quietly=TRUE)) stop("Install BioAge to calculate modified PhenoAge.")
  train_y <- rsf_outcome(train,time_col,event_col,"Training")
  test_y <- rsf_outcome(test,time_col,event_col,"Test")
  a <- mortality_baseline_inputs(train);b <- mortality_baseline_inputs(test)
  clinical <- function(data) {
    frame <- data[,unname(bioage_clinical_fields),drop=FALSE]
    names(frame) <- names(bioage_clinical_fields)
    score <- calculate_clinical_phenoage(frame)
    if (!all(score$Formula_Valid)) stop("Levine requires finite clinical inputs and positive CRP (mg/dL). No patients were removed.")
    score$Clinical_MortalityScore
  }
  clinical_a <- clinical(a);clinical_b <- clinical(b)
  fields <- c(bioage_phenoage_markers,"age")
  if (any(!is.finite(as.matrix(a[,fields]))) || any(!is.finite(as.matrix(b[,fields]))))
    stop("Modified BioAge inputs are missing/non-finite. Required: ",paste(fields,collapse=", "),". No imputation or row dropping is performed.")
  multiplier <- switch(time_unit,Months=1,Years=12,Days=12/365.25,stop("Unknown follow-up unit."))
  a$time <- train_y$time*multiplier;a$status <- train_y$event
  # BioAge hardcodes 120 MONTHS internally. Convert a private outcome copy.
  # Test outcomes are deliberately NOT passed to package projection.
  warnings <- character()
  fit <- withCallingHandlers(withr::with_options(list(na.action="na.fail"),
    BioAge::phenoage_calc(a,biomarkers=bioage_phenoage_markers,fit=NULL,orig=FALSE)),
    warning=function(w) {warnings <<- c(warnings,conditionMessage(w));invokeRestart("muffleWarning")})
  projection <- withCallingHandlers(BioAge::phenoage_calc(b,
    biomarkers=bioage_phenoage_markers,fit=fit$fit,orig=FALSE),
    warning=function(w) {warnings <<- c(warnings,conditionMessage(w));invokeRestart("muffleWarning")})
  if (any(grepl("converg|hessian|singular|failed",warnings,ignore.case=TRUE)))
    stop("BioAge reported a fitting warning requiring review: ",paste(unique(warnings),collapse="; "))
  # The native age conversion can be unstable for extreme risks. Evaluate the
  # fitted Gompertz linear predictor directly: same mortality ranking, no age gap.
  risk <- function(data) {
    coef <- fit$fit$coef
    if (!all(c("rate",fields) %in% rownames(coef))) stop("BioAge returned an unexpected coefficient schema.")
    as.numeric(as.matrix(data[,fields]) %*% coef[fields,"coef"] + coef["rate","coef"])
  }
  ans <- list(
    `Levine Clinical PhenoAge`=baseline_result(clinical_a,clinical_b,train_y,test_y,b$age),
    `BioAge modified PhenoAge`=baseline_result(risk(a),risk(b),train_y,test_y,b$age))
  ans[[1]]$shap_weights <- stats::setNames(phenoage_weights, unname(bioage_clinical_fields[names(phenoage_weights)]))
  ans[[1]]$shap_log_crp <- TRUE
  ans[[2]]$shap_weights <- stats::setNames(fit$fit$coef[fields, "coef"], fields)
  ans[[2]]$fit <- fit$fit
  ans[[2]]$package_projection <- projection$data$phenoage
  ans[[2]]$warnings <- unique(warnings)
  ans
}
