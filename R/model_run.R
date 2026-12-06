.nl_vars <- c("age", "asa", "albumin", "pulse", "sbp", "urea", "wbc", "gcs", "malignancy",
              "dyspnoea", "urgency", "indication", "soiling")
.nl_alias <- c(age_years = "age", ageonarrival = "age", asa_grade = "asa", asagrade = "asa",
               asascore = "asa", asa_score = "asa", albumin_g_l = "albumin", preoplowestalbumin = "albumin",
               heart_rate = "pulse", heartrate = "pulse", hr = "pulse",
               systolic_bp = "sbp", systolicbloodpressure = "sbp", systolic = "sbp",
               systolic_blood_pressure = "sbp", urea_mmol_l = "urea", white_cell_count = "wbc",
               whitecellcount = "wbc", wcc = "wbc", whitebloodcellcount = "wbc",
               glasgow_coma_score = "gcs", glasgowcomascore = "gcs", diagnosedmalignancy = "malignancy",
               anticipated_malignancy = "malignancy", respiratory = "dyspnoea", dyspnea = "dyspnoea",
               respiratorysigns = "dyspnoea", ncepod_urgency = "urgency", ncepodurgency = "urgency",
               indications = "indication", indicationforsurgery = "indication",
               peritoneal_soiling = "soiling", pred_peritsoil = "soiling")

#' NELA risk (ModelsCloud entry point)
#' @param ... The input fields as named arguments, or one unnamed list.
#' @param model_input Named list of inputs; see [nela_prs()].
#' @return See [nela_prs()]; inputs echoed under `input`.
#' @export
model_run <- function(..., model_input = NULL) {
  dots <- list(...)
  if (is.null(model_input) && length(dots) == 1L && is.null(names(dots)) && is.list(dots[[1]])) {
    model_input <- dots[[1]]
    dots <- list()
  }
  args <- .nl_normalize(model_input, dots, .nl_vars, .nl_alias)
  if (is.null(args)) stop("No input supplied.", call. = FALSE)
  missing <- setdiff(.nl_vars, names(args))
  if (length(missing))
    stop("Missing input(s): ", paste(missing, collapse = ", "),
         ". Required: age, asa, albumin (g/L), pulse, sbp (mmHg), urea (mmol/L), wbc (10^9/L), gcs, ",
         "malignancy (none/primary/nodal/distant), dyspnoea (none/mild/moderate/severe), ",
         "urgency (>18h/6-18h/2-6h/<2h), indication, soiling (none/serous/localised pus/free).",
         call. = FALSE)
  if (is.list(args$indication)) args$indication <- unlist(args$indication, use.names = FALSE)
  res <- do.call(nela_prs, args[.nl_vars])
  c(list(model = "NELA parsimonious risk score (2023; coefficients of April 2023)",
         outcome = "Death within 30 days of emergency laparotomy (adults, England and Wales)"),
    res, list(input = args[.nl_vars]))
}

#' Example inputs
#' @param n Optional number of rows.
#' @param ... Ignored.
#' @export
get_sample_input <- function(n = NULL, ...) {
  rows <- list(
    get_default_input(),
    list(age = 82, asa = 4, albumin = 24, pulse = 118, sbp = 92, urea = 18.5, wbc = 21,
         gcs = 13, malignancy = "distant", dyspnoea = "moderate", urgency = "<2h",
         indication = c("perforation", "necrosis"), soiling = "free"),
    list(age = 45, asa = 2, albumin = 40, pulse = 88, sbp = 135, urea = 5, wbc = 9,
         gcs = 15, malignancy = "none", dyspnoea = "none", urgency = ">18h",
         indication = "small bowel obstruction", soiling = "none"))
  if (!is.null(n)) rows <- utils::head(rows, n)
  rows
}

#' Default input (the nela-api README worked example)
#' @param ... Ignored.
#' @export
get_default_input <- function(...) {
  list(age = 65, asa = 3, albumin = 30, pulse = 85, sbp = 130, urea = 7, wbc = 12, gcs = 14,
       malignancy = "nodal", dyspnoea = "severe", urgency = "2-6h", indication = "sepsis",
       soiling = "free")
}
