rows <- jsonlite::fromJSON(test_path("nela_sim_v4_rows.json"), simplifyVector = FALSE)

run_row <- function(r) {
  nela_prs(age = r$age, asa = r$asa, albumin = r$albumin, pulse = r$pulse, sbp = r$sbp, urea = r$urea,
           wbc = r$wbc, gcs = r$gcs, malignancy = r$malignancy, dyspnoea = r$dyspnoea,
           urgency = r$urgency, indication = unlist(r$indication), soiling = r$soiling)
}

test_that("rows of NELA's simulated dataset v4 are reproduced", {
  for (r in rows) {
    o <- run_row(r)
    expect_identical(o$scored, r$official_scored, info = paste("index", r$index))
    if (isTRUE(r$official_scored)) {
      expect_equal(o$linear_predictor, r$logit_pred_risk, tolerance = 1e-12, info = paste("index", r$index))
      expect_equal(round(o$risk_percent, 3), r$predicted_risk_3dp, info = paste("index", r$index))
      g <- tolower(r$final_indication); if (g == "bleeding") g <- "haemorrhage"
      expect_identical(o$indication_group, g, info = paste("index", r$index))
    }
  }
})

test_that("the nela-api README example gives 22.151%", {
  o <- model_run(model_input = get_default_input())
  expect_true(o$scored)
  expect_equal(round(o$risk_percent, 3), 22.151)
})

test_that("haemorrhage outranks other; other alone is obstruction", {
  expect_identical(nela_indication_group(c("haemorrhage", "wound dehiscence"))$group, "haemorrhage")
  expect_identical(nela_indication_group("planned relook")$group, "obstruction")
  expect_identical(nela_indication_group(c("volvulus", "perforation", "necrosis"))$group, "ischaemia")
  expect_identical(nela_indication_group(c("Tender small bowel obstruction", "Haemorrhage"))$group, "obstruction")
})

test_that("Winsorisation is on the log scale for urea and WBC", {
  base <- get_default_input()
  a <- do.call(nela_prs, modifyList(base, list(urea = exp(3.7))))
  b <- do.call(nela_prs, modifyList(base, list(urea = 90)))
  expect_equal(a$linear_predictor, b$linear_predictor)
  # 40.4 (the data dictionary's rounded limit) is below exp(3.7) = 40.447, so not clamped
  c1 <- do.call(nela_prs, modifyList(base, list(urea = 40.4)))
  c2 <- do.call(nela_prs, modifyList(base, list(urea = 41)))
  expect_false(isTRUE(all.equal(c1$linear_predictor, c2$linear_predictor)))
  expect_equal(c2$linear_predictor, b$linear_predictor)
  expect_equal(do.call(nela_prs, modifyList(base, list(wbc = 80)))$values_used$ln_wbc, 3.6)
  expect_equal(do.call(nela_prs, modifyList(base, list(wbc = 1)))$values_used$ln_wbc, 0.8)
})

test_that("out-of-range or unknown values give no score with reasons", {
  base <- get_default_input()
  o <- do.call(nela_prs, modifyList(base, list(albumin = 71)))
  expect_false(o$scored); expect_true(is.na(o$risk_percent))
  expect_match(o$no_score_reasons, "albumin")
  o <- do.call(nela_prs, modifyList(base, list(gcs = 14.5)))
  expect_false(o$scored)
  o <- do.call(nela_prs, modifyList(base, list(age = 17)))
  expect_false(o$scored)
  o <- do.call(nela_prs, modifyList(base, list(urgency = "soon")))
  expect_false(o$scored); expect_match(o$no_score_reasons, "urgency")
  o <- do.call(nela_prs, modifyList(base, list(indication = character(0))))
  expect_false(o$scored); expect_match(o$no_score_reasons, "no indication")
  o <- do.call(nela_prs, modifyList(base, list(indication = "appendicitis")))
  expect_false(o$scored); expect_match(o$no_score_reasons, "not recognised", all = FALSE)
})

test_that("boundaries of the computation ranges are scored", {
  base <- get_default_input()
  for (ch in list(list(age = 18), list(age = 116), list(albumin = 0), list(albumin = 70), list(pulse = 40),
                  list(pulse = 175), list(sbp = 50), list(sbp = 200), list(urea = 1), list(urea = 90),
                  list(wbc = 1), list(wbc = 80), list(gcs = 3), list(asa = 1), list(asa = 5)))
    expect_true(do.call(nela_prs, modifyList(base, ch))$scored, info = names(ch))
})

test_that("labels are accepted in several spellings", {
  base <- get_default_input()
  ref <- do.call(nela_prs, base)$linear_predictor
  alt <- modifyList(base, list(malignancy = "Nodal", dyspnoea = "Dyspnoea at rest/rate >30 at rest or CXR: fibrosis or consolidation",
                               urgency = "BT 2 - 6", soiling = "Free pus blood or bowel contents"))
  expect_equal(do.call(nela_prs, alt)$linear_predictor, ref)
  expect_equal(do.call(nela_prs, modifyList(base, list(soiling = TRUE)))$linear_predictor, ref)
  expect_equal(do.call(nela_prs, modifyList(base, list(urgency = "< 2 h")))$terms$urgency_lt2h, 0.57310)
  expect_equal(do.call(nela_prs, modifyList(base, list(urgency = "> 18 hours")))$terms$urgency_lt2h, 0)
})

test_that("the gateway returns JSON and errors on missing inputs", {
  js <- gateway(model_input = get_default_input())
  expect_match(js, "22.15")
  expect_error(model_run(model_input = list(age = 70)), "Missing input")
  expect_length(get_sample_input(), 3)
  for (s in get_sample_input()) expect_true(model_run(model_input = s)$scored)
})
