# NELA parsimonious risk score (PRS), 2023 model.
# Source: NELA, "NELA parsimonious risk score for adult patients undergoing
# laparotomy after an emergency admission (PRS)", technical document, April
# 2023 (coefficients to 5 dp, p.4; Winsorisation limits p.3; centring p.4);
# Eugene N, et al. Anaesthesia 2023;78:1262-1271, Table 3.
# Validity ("no score") rules: NELA simulated dataset v4 (2024-05-31), data
# dictionary, "Range of permitted values for model computation".

.nl_coef <- c(
  intercept = -3.04678,
  age = 0.06660,
  asa3 = 1.13007, asa4 = 1.76293, asa5 = 2.55345,
  asa3_age = -0.03021, asa4_age = -0.03356, asa5_age = -0.04676,
  albumin = -0.04323,
  pulse = 0.01265, pulse_sq = -0.00012,
  sbp = -0.00683, sbp_sq = 0.00011,
  ln_urea = 0.38002,
  ln_wbc = 0.02041, ln_wbc_sq = 0.24153,
  gcs14 = 0.41557, gcs3_13 = 0.64480,
  malignancy_primary = 0.19201, malignancy_nodal = 0.50610, malignancy_distant = 0.94309,
  dyspnoea_mild = 0.35378, dyspnoea_moderate_severe = 0.60700,
  urgency_6_18h = 0.03782, urgency_2_6h = 0.14779, urgency_lt2h = 0.57310,
  indication_sepsis = 0.02812, indication_ischaemia = 0.56948, indication_haemorrhage = -0.40615,
  soiling_free = 0.29453)

# Computation ranges: outside them NELA gives no score (closed intervals).
.nl_range <- list(age = c(18, 116), asa = c(1, 5), albumin = c(0, 70), pulse = c(40, 175),
                  sbp = c(50, 200), urea = c(1, 90), wbc = c(1, 80), gcs = c(3, 15))

# Indications and their groups (NELA PRS document, Table 2; simulated data).
# When several groups are present the patient takes the highest-ranked one:
# ischaemia > sepsis > obstruction > haemorrhage > other; "other" alone is
# treated as obstruction (reference).
.nl_indications <- c(
  haemorrhage = "haemorrhage", hemorrhage = "haemorrhage", bleeding = "haemorrhage",
  obstruction = "obstruction", volvulus = "obstruction", incarceratedhernia = "obstruction",
  internalhernia = "obstruction", obstructingincisionhernia = "obstruction",
  obstructingincisionalhernia = "obstruction", intussusception = "obstruction",
  pseudoobstruction = "obstruction", foreignbody = "obstruction",
  gastricoutletobstruction = "obstruction", smallbowelobstruction = "obstruction",
  largebowelobstruction = "obstruction", tendersmallbowelobstruction = "obstruction",
  nontendersmallbowelobstruction = "obstruction", tenderlargebowelobstruction = "obstruction",
  nontenderlargebowelobstruction = "obstruction", hiatushernia = "obstruction",
  sepsis = "sepsis", phlegmon = "sepsis", pneumoperitoneum = "sepsis", iatrogenicinjury = "sepsis",
  anastomoticleak = "sepsis", perforation = "sepsis", peritonitis = "sepsis",
  abdominalabscess = "sepsis", intestinalfistula = "sepsis", sepsisother = "sepsis",
  ischaemia = "ischaemia", ischemia = "ischaemia", necrosis = "ischaemia", acidosis = "ischaemia",
  colitis = "ischaemia",
  other = "other", wounddehiscence = "other", abdocompartmentsynd = "other",
  abdominalcompartmentsyndrome = "other", plannedrelook = "other")
.nl_group_rank <- c(other = 0, haemorrhage = 1, obstruction = 2, sepsis = 3, ischaemia = 4)

.nl_key <- function(x) gsub("[^a-z0-9]", "", tolower(trimws(as.character(x))))

.nl_levels <- list(
  malignancy = c(none = "none", no = "none", primary = "primary", primaryonly = "primary",
                 solitary = "primary", nodal = "nodal", distant = "distant"),
  dyspnoea = c(none = "none", no = "none", nodyspnoea = "none",
               mild = "mild", dyspnoeaonexertionorcxrmildcoad = "mild",
               moderate = "moderate", dyspnoealimitingexertionto1flightorcxrmoderatecoad = "moderate",
               severe = "severe", atrest = "severe",
               dyspnoeaatrestrate30atrestorcxrfibrosisorconsolidation = "severe"),
  urgency = c(gt18 = ">18h", gt18h = ">18h", more18h = ">18h",
              bt618 = "6-18h", `618` = "6-18h", `618h` = "6-18h",
              bt26 = "2-6h", `26` = "2-6h", `26h` = "2-6h",
              lt2 = "<2h", lt2h = "<2h", less2h = "<2h"),
  soiling = c(none = "none", no = "none", false = "none", serous = "serous", serousfluid = "serous",
              localisedpus = "localised pus", localizedpus = "localised pus", localpus = "localised pus",
              free = "free", true = "free", freepusbloodorbowelcontents = "free",
              freebowelcontentpusorblood = "free", freepusbloodorbowelcontent = "free"))

# Map a categorical input to its canonical level; NA if unrecognised.
.nl_level <- function(x, field) {
  if (is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x))) return(NA_character_)
  if (is.logical(x) && field == "soiling") return(if (isTRUE(x[1])) "free" else "none")
  k <- .nl_key(x[1])
  if (field == "urgency") {
    raw <- sub("(hours?|hrs?|h)$", "", gsub("\\s", "", tolower(as.character(x[1]))))
    if (grepl("^(>|gt)18", raw)) return(">18h")
    if (grepl("^(<|lt)2$", raw)) return("<2h")
  }
  v <- unname(.nl_levels[[field]][k])
  if (length(v) == 0 || is.na(v)) NA_character_ else v
}

#' Group surgical indications as in the NELA PRS
#'
#' @param indication Character vector of indications (e.g. "perforation",
#'   "volvulus") or groups ("haemorrhage", "obstruction", "sepsis",
#'   "ischaemia", "other"). Spacing, case and punctuation are ignored.
#' @return A list: `group` (the indication group used by the model, with
#'   "other" alone reported as "obstruction"), `group_before_other_rule`, and
#'   `unrecognised` (any names not matched).
#' @export
nela_indication_group <- function(indication) {
  ind <- unlist(indication, use.names = FALSE)
  ind <- ind[!is.na(ind) & nzchar(trimws(as.character(ind)))]
  keys <- .nl_key(ind)
  groups <- unname(.nl_indications[keys])
  unrec <- as.character(ind[is.na(groups)])
  groups <- groups[!is.na(groups)]
  if (!length(groups)) return(list(group = NA_character_, group_before_other_rule = NA_character_,
                                   unrecognised = unrec))
  top <- names(which.max(.nl_group_rank[unique(groups)]))
  list(group = if (top == "other") "obstruction" else top, group_before_other_rule = top,
       unrecognised = unrec)
}

#' NELA parsimonious risk score (2023)
#'
#' Predicted risk of death within 30 days of emergency laparotomy in adults,
#' from the NELA parsimonious risk score in use since 1 April 2023.
#'
#' Continuous inputs are Winsorised then centred as NELA specifies: albumin
#' 10-55 g/L (not centred), pulse 55-145 (centred at 91), systolic BP 70-190
#' (centred at 127), ln urea 0.5-3.7 (centred at 1.9), ln white cell count
#' 0.8-3.6 (centred at 2.4); age is centred at 64. NELA gives no score when an
#' input is missing or outside the computation range (age 18-116, ASA 1-5,
#' albumin 0-70, pulse 40-175, SBP 50-200, urea 1-90, WBC 1-80, GCS integer
#' 3-15), when a categorical value is not one of its levels, or when no
#' indication is given; NELA advises that such patients be treated as high
#' risk.
#'
#' @param age Age in years.
#' @param asa ASA physical status, 1-5.
#' @param albumin Lowest pre-operative albumin, g/L.
#' @param pulse Heart rate, beats/min.
#' @param sbp Systolic blood pressure, mmHg.
#' @param urea Urea, mmol/L.
#' @param wbc White cell count, 10^9/L.
#' @param gcs Glasgow Coma Score, 3-15.
#' @param malignancy Anticipated malignancy: "none", "primary" (primary only),
#'   "nodal" or "distant".
#' @param dyspnoea "none"; "mild" (on exertion, or CXR mild COAD); "moderate"
#'   (limiting exertion to less than one flight, or CXR moderate COAD);
#'   "severe" (at rest or rate over 30 at rest, or CXR fibrosis or
#'   consolidation). Moderate and severe share one coefficient.
#' @param urgency NCEPOD urgency as time to theatre: ">18h", "6-18h", "2-6h"
#'   or "<2h".
#' @param indication One or more indications or indication groups; see
#'   [nela_indication_group()].
#' @param soiling Anticipated peritoneal soiling: "none", "serous", "localised
#'   pus" or "free" (free pus, blood or bowel contents). Only "free" adds risk.
#'   `TRUE`/`FALSE` are read as free / not free.
#' @return A list with `scored`, `risk_percent` (full precision),
#'   `risk_percent_1dp`, `linear_predictor`, `indication_group`, `terms` (each
#'   item's contribution), `values_used` (after Winsorisation), and
#'   `no_score_reasons`.
#' @export
nela_prs <- function(age, asa, albumin, pulse, sbp, urea, wbc, gcs, malignancy, dyspnoea,
                     urgency, indication, soiling) {
  num <- function(x) {
    if (is.null(x) || length(x) == 0) return(NA_real_)
    v <- suppressWarnings(as.numeric(x[1]))
    if (length(v) == 0) NA_real_ else v
  }
  x <- list(age = num(age), asa = num(asa), albumin = num(albumin), pulse = num(pulse),
            sbp = num(sbp), urea = num(urea), wbc = num(wbc), gcs = num(gcs))
  reasons <- character(0)
  for (nm in names(x)) {
    v <- x[[nm]]; r <- .nl_range[[nm]]
    if (is.na(v)) reasons <- c(reasons, sprintf("%s is missing or not a number", nm))
    else if (v < r[1] || v > r[2])
      reasons <- c(reasons, sprintf("%s %s is outside the model's range %s-%s", nm, format(v), r[1], r[2]))
  }
  if (!is.na(x$asa) && x$asa != round(x$asa)) reasons <- c(reasons, "asa must be a whole number 1-5")
  if (!is.na(x$gcs) && x$gcs != round(x$gcs)) reasons <- c(reasons, "gcs must be a whole number 3-15")
  lv <- list(malignancy = .nl_level(malignancy, "malignancy"), dyspnoea = .nl_level(dyspnoea, "dyspnoea"),
             urgency = .nl_level(urgency, "urgency"), soiling = .nl_level(soiling, "soiling"))
  raw_cat <- list(malignancy = malignancy, dyspnoea = dyspnoea, urgency = urgency, soiling = soiling)
  for (nm in names(lv)) if (is.na(lv[[nm]])) {
    rv <- raw_cat[[nm]]
    reasons <- c(reasons, if (is.null(rv) || length(rv) == 0 || all(is.na(rv)))
      sprintf("%s is missing", nm) else sprintf("%s '%s' is not a recognised value", nm, as.character(rv[1])))
  }
  ig <- nela_indication_group(if (is.null(indication)) character(0) else indication)
  if (length(ig$unrecognised))
    reasons <- c(reasons, sprintf("indication '%s' is not recognised", ig$unrecognised))
  if (is.na(ig$group)) reasons <- c(reasons, "no indication given")

  out <- list(scored = FALSE, risk_percent = NA_real_, risk_percent_1dp = NA_real_,
              linear_predictor = NA_real_, indication_group = ig$group,
              indication_group_before_other_rule = ig$group_before_other_rule,
              terms = NULL, values_used = NULL, no_score_reasons = reasons)
  if (length(reasons)) {
    out$note <- "No score: NELA gives no score for this input and advises that such patients be treated as high risk."
    return(out)
  }

  b <- .nl_coef
  age_c <- x$age - 64
  alb <- min(max(x$albumin, 10), 55)
  pulse_c <- min(max(x$pulse, 55), 145) - 91
  sbp_c <- min(max(x$sbp, 70), 190) - 127
  lnurea_c <- min(max(log(x$urea), 0.5), 3.7) - 1.9
  lnwbc_c <- min(max(log(x$wbc), 0.8), 3.6) - 2.4
  a3 <- x$asa == 3; a4 <- x$asa == 4; a5 <- x$asa == 5
  terms <- c(
    intercept = b[["intercept"]],
    age = b[["age"]] * age_c,
    asa3 = b[["asa3"]] * a3, asa4 = b[["asa4"]] * a4, asa5 = b[["asa5"]] * a5,
    asa3_age = b[["asa3_age"]] * a3 * age_c, asa4_age = b[["asa4_age"]] * a4 * age_c,
    asa5_age = b[["asa5_age"]] * a5 * age_c,
    albumin = b[["albumin"]] * alb,
    pulse = b[["pulse"]] * pulse_c, pulse_sq = b[["pulse_sq"]] * pulse_c^2,
    sbp = b[["sbp"]] * sbp_c, sbp_sq = b[["sbp_sq"]] * sbp_c^2,
    ln_urea = b[["ln_urea"]] * lnurea_c,
    ln_wbc = b[["ln_wbc"]] * lnwbc_c, ln_wbc_sq = b[["ln_wbc_sq"]] * lnwbc_c^2,
    gcs14 = b[["gcs14"]] * (x$gcs == 14), gcs3_13 = b[["gcs3_13"]] * (x$gcs <= 13),
    malignancy_primary = b[["malignancy_primary"]] * (lv$malignancy == "primary"),
    malignancy_nodal = b[["malignancy_nodal"]] * (lv$malignancy == "nodal"),
    malignancy_distant = b[["malignancy_distant"]] * (lv$malignancy == "distant"),
    dyspnoea_mild = b[["dyspnoea_mild"]] * (lv$dyspnoea == "mild"),
    dyspnoea_moderate_severe = b[["dyspnoea_moderate_severe"]] * (lv$dyspnoea %in% c("moderate", "severe")),
    urgency_6_18h = b[["urgency_6_18h"]] * (lv$urgency == "6-18h"),
    urgency_2_6h = b[["urgency_2_6h"]] * (lv$urgency == "2-6h"),
    urgency_lt2h = b[["urgency_lt2h"]] * (lv$urgency == "<2h"),
    indication_sepsis = b[["indication_sepsis"]] * (ig$group == "sepsis"),
    indication_ischaemia = b[["indication_ischaemia"]] * (ig$group == "ischaemia"),
    indication_haemorrhage = b[["indication_haemorrhage"]] * (ig$group == "haemorrhage"),
    soiling_free = b[["soiling_free"]] * (lv$soiling == "free"))
  lp <- sum(terms)
  p <- 1 / (1 + exp(-lp))
  out$scored <- TRUE
  out$risk_percent <- 100 * p
  out$risk_percent_1dp <- round(100 * p, 1)
  out$linear_predictor <- lp
  out$terms <- as.list(terms)
  out$values_used <- list(age = x$age, asa = x$asa, albumin = alb, pulse = pulse_c + 91, sbp = sbp_c + 127,
                          ln_urea = lnurea_c + 1.9, ln_wbc = lnwbc_c + 2.4, gcs = x$gcs,
                          malignancy = lv$malignancy, dyspnoea = lv$dyspnoea, urgency = lv$urgency,
                          soiling = lv$soiling)
  out$no_score_reasons <- character(0)
  out
}
