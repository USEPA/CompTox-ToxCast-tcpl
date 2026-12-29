build_mc4_from_mc3 <- function(mc3_dat, fitmodels_by_spid = NULL) {
  spids <- unique(mc3_dat$spid)
  mc4_list <- lapply(spids, function(s) {
    models <- if (!is.null(fitmodels_by_spid) && s %in% names(fitmodels_by_spid)) {
      fitmodels_by_spid[[s]]
    } else {
      c("cnst", "hill", "gnls", "poly1", "poly2", "pow", "exp2", "exp3", "exp4", "exp5")
    }
    tcpl:::tcplFit2(mc3_dat[spid == s], fitmodels = models)
  })
  mc4_raw <- data.table::rbindlist(mc4_list)
  mc4_raw[, m4id := seq_len(.N)]

  unnested <- data.table::rbindlist(
    setNames(lapply(mc4_raw$fitparams, tcpl:::tcplFit2_unnest), mc4_raw$m4id),
    idcol = "m4id"
  )
  unnested[, m4id := as.integer(m4id)]
  mc4_wide <- data.table::dcast(unnested, m4id ~ model + model_param, value.var = "model_val")
  mc4_wide[, errfun_dt4 := NA_real_]
  mc4_wide[, all_onesd := 1]
  mc4_wide[, all_bmed := 0]

  summary_cols <- c(
    "m4id", "aeid", "spid", "bmad", "resp_max", "resp_min",
    "max_mean", "max_mean_conc", "min_mean", "min_mean_conc",
    "max_med", "max_med_conc", "min_med", "min_med_conc",
    "max_med_diff", "max_med_diff_conc", "conc_max", "conc_min",
    "nconc", "npts", "nrep", "nmed_gtbl_pos", "nmed_gtbl_neg"
  )
  merge(mc4_raw[, ..summary_cols], mc4_wide, by = "m4id")
}

test_that("ow_loec.coff sets top to max median response in direction of fit loec", {
  concs <- c(0.1, 0.1, 0.1, 1, 1, 1, 10, 10, 10, 30, 30, 30, 100, 100, 100)
  mc3_dat <- data.table::data.table(
    m0id = 1:60, m1id = 1:60, m2id = 1:60, m3id = 1:60,
    aeid = 999L, bmad = 1, osd = 1,
    spid = rep(c("SPID_POS", "SPID_NEG", "SPID_NONE_FIT", "SPID_NO_LOEC"), each = 15),
    conc = rep(concs, 4),
    resp = c(
      # Positive LOEC at 10 (med = 25), larger medians at 30 (40) and 100 (60)
      c(0, 1, -1,  2, -2, 0,  22, 25, 28,  38, 40, 42,  55, 60, 65),
      # Negative LOEC at 10 (med = -25), larger negative at 30 (-45), positive spike at 100 (+70)
      c(0, 1, -1,  2, -2, 0,  -22, -25, -28,  -42, -45, -48,  70, 75, 5),
      # Only cnst model fit in tcplfit2 (fit_method = "none"), positive LOEC at 100 (med = 25)
      c(0, 0, 0,  0, 0, 0,  0, 0, 0,  0, 0, 0,  22, 25, 28),
      # Parametric trend below cutoff (no LOEC), so hitc should be 0 and top omitted
      c(0, 1, -1,  3, 4, 5,  7, 8, 9,  11, 12, 13,  15, 16, 17)
    )
  )

  mc4_dat <- build_mc4_from_mc3(mc3_dat, fitmodels_by_spid = list(SPID_NONE_FIT = c("cnst")))
  agg_dat <- mc3_dat[mc4_dat[, .(m4id, spid)], on = "spid"][
    , .(aeid, m4id, m3id, m2id, m1id, m0id, spid, conc, resp)
  ]

  local_mocked_bindings(
    check_tcpl_db_schema = function() TRUE,
    tcplMthdLoad = function(lvl, id, type) {
      data.table::data.table(mthd = c("pc20", "ow_loec.coff"), ordr = 1:2)
    },
    tcplLoadData = function(lvl, fld = NULL, val = NULL, type = "mc", add.fld = TRUE) {
      if (lvl == 4L) return(data.table::copy(mc4_dat))
      if (lvl == 3L) return(data.table::copy(mc3_dat))
      if (lvl == "agg") return(data.table::copy(agg_dat))
      stop("unexpected lvl")
    },
    .package = "tcpl"
  )

  res <- tcpl:::mc5(ae = 999L, wr = FALSE)
  expect_true(res[[1]])
  out <- res[[2]]

  # Every m4id has at most one top entry
  expect_equal(out[hit_param == "top", .N, by = m4id][, max(N)], 1)

  # SPID_POS (m4id 1): positive LOEC -> top is max positive median (60)
  expect_equal(out[m4id == 1 & hit_param == "top", hit_val], 60)
  expect_equal(unique(out[m4id == 1, hitc]), 1)

  # SPID_NEG (m4id 2): negative LOEC -> top is max negative median (-45), not +70
  expect_equal(out[m4id == 2 & hit_param == "top", hit_val], -45)
  expect_equal(unique(out[m4id == 2, hitc]), 1)

  # SPID_NONE_FIT (m4id 3): fit_method == "none" -> top still added as 25
  expect_equal(out[m4id == 3 & hit_param == "top", hit_val], 25)
  expect_equal(unique(out[m4id == 3, hitc]), 1)

  # SPID_NO_LOEC (m4id 4): no LOEC -> hitc == 0 and no top parameter
  expect_equal(nrow(out[m4id == 4 & hit_param == "top"]), 0)
  expect_equal(unique(out[m4id == 4, hitc]), 0)
  expect_true(all(out$modl == "loec"))
  expect_true(all(out$fitc == 100L))
  expect_true(all(out$model_type == 1))
})

test_that("ow_loec.coff handles endpoint where no sample has a loec", {
  concs <- c(0.1, 0.1, 0.1, 1, 1, 1, 10, 10, 10, 30, 30, 30, 100, 100, 100)
  mc3_dat <- data.table::data.table(
    m0id = 1:15, m1id = 1:15, m2id = 1:15, m3id = 1:15,
    aeid = 999L, bmad = 1, osd = 1,
    spid = "SPID_NO_LOEC",
    conc = concs,
    resp = c(0, 1, -1,  3, 4, 5,  7, 8, 9,  11, 12, 13,  15, 16, 17)
  )

  mc4_dat <- build_mc4_from_mc3(mc3_dat)
  agg_dat <- mc3_dat[mc4_dat[, .(m4id, spid)], on = "spid"][
    , .(aeid, m4id, m3id, m2id, m1id, m0id, spid, conc, resp)
  ]

  local_mocked_bindings(
    check_tcpl_db_schema = function() TRUE,
    tcplMthdLoad = function(lvl, id, type) {
      data.table::data.table(mthd = c("pc20", "ow_loec.coff"), ordr = 1:2)
    },
    tcplLoadData = function(lvl, fld = NULL, val = NULL, type = "mc", add.fld = TRUE) {
      if (lvl == 4L) return(data.table::copy(mc4_dat))
      if (lvl == 3L) return(data.table::copy(mc3_dat))
      if (lvl == "agg") return(data.table::copy(agg_dat))
      stop("unexpected lvl")
    },
    .package = "tcpl"
  )

  res <- tcpl:::mc5(ae = 999L, wr = FALSE)
  expect_true(res[[1]])
  out <- res[[2]]
  expect_equal(unique(out$hitc), 0)
  expect_equal(nrow(out[hit_param == "top"]), 0)
})

test_that("include_loec.coff preserves tcplfit2 top without duplicating top", {
  concs <- c(0.1, 0.1, 0.1, 1, 1, 1, 10, 10, 10, 30, 30, 30, 100, 100, 100)
  mc3_dat <- data.table::data.table(
    m0id = 1:15, m1id = 1:15, m2id = 1:15, m3id = 1:15,
    aeid = 999L, bmad = 1, osd = 1,
    spid = "SPID_POS",
    conc = concs,
    resp = c(0, 1, -1,  2, -2, 0,  22, 25, 28,  38, 40, 42,  55, 60, 65)
  )

  mc4_dat <- build_mc4_from_mc3(mc3_dat)
  agg_dat <- mc3_dat[mc4_dat[, .(m4id, spid)], on = "spid"][
    , .(aeid, m4id, m3id, m2id, m1id, m0id, spid, conc, resp)
  ]

  local_mocked_bindings(
    check_tcpl_db_schema = function() TRUE,
    tcplMthdLoad = function(lvl, id, type) {
      data.table::data.table(mthd = c("pc20", "include_loec.coff"), ordr = 1:2)
    },
    tcplLoadData = function(lvl, fld = NULL, val = NULL, type = "mc", add.fld = TRUE) {
      if (lvl == 4L) return(data.table::copy(mc4_dat))
      if (lvl == 3L) return(data.table::copy(mc3_dat))
      if (lvl == "agg") return(data.table::copy(agg_dat))
      stop("unexpected lvl")
    },
    .package = "tcpl"
  )

  expected_tcplhit2 <- tcpl:::tcplHit2(data.table::copy(mc4_dat)[, coff := 20], coff = 20)
  expected_top <- expected_tcplhit2[hit_param == "top", hit_val]

  res <- tcpl:::mc5(ae = 999L, wr = FALSE)
  expect_true(res[[1]])
  out <- res[[2]]
  expect_equal(nrow(out[hit_param == "top"]), 1)
  expect_equal(out[hit_param == "top", hit_val], expected_top)
  expect_equal(out[hit_param == "loec", hit_val], 10)
  expect_true(all(out$modl != "loec"))
})

test_that("ow_loec.coff handles loec_med == 0 tie-breaker branch", {
  concs <- c(0.1, 0.1, 1, 1, 10, 10, 30, 30, 100, 100)
  mc3_dat <- data.table::data.table(
    m0id = 1:30, m1id = 1:30, m2id = 1:30, m3id = 1:30,
    aeid = 999L, bmad = 1, osd = 1,
    spid = rep(c("SPID_TIE_POS", "SPID_TIE_NEG", "SPID_TIE_EXACT"), each = 10),
    conc = rep(concs, 3),
    resp = c(
      # Symmetric reps at LOEC conc=10 (-25, 25 -> loec_med == 0); |50| > |-30| -> 50
      c(0, 0,  -30, 10,  -25, 25,  45, 55,  -30, -30),
      # Symmetric reps at LOEC conc=10 (-25, 25 -> loec_med == 0); |-50| > |30| -> -50
      c(0, 0,  -10, 10,  -25, 25,  25, 35,  -55, -45),
      # Symmetric reps at LOEC conc=10 (-25, 25 -> loec_med == 0); |40| == |-40| -> 40
      c(0, 0,  0, 0,     -25, 25,  40, 40,  -40, -40)
    )
  )

  mc4_dat <- build_mc4_from_mc3(mc3_dat)
  agg_dat <- mc3_dat[mc4_dat[, .(m4id, spid)], on = "spid"][
    , .(aeid, m4id, m3id, m2id, m1id, m0id, spid, conc, resp)
  ]

  local_mocked_bindings(
    check_tcpl_db_schema = function() TRUE,
    tcplMthdLoad = function(lvl, id, type) {
      data.table::data.table(mthd = c("pc20", "ow_loec.coff"), ordr = 1:2)
    },
    tcplLoadData = function(lvl, fld = NULL, val = NULL, type = "mc", add.fld = TRUE) {
      if (lvl == 4L) return(data.table::copy(mc4_dat))
      if (lvl == 3L) return(data.table::copy(mc3_dat))
      if (lvl == "agg") return(data.table::copy(agg_dat))
      stop("unexpected lvl")
    },
    .package = "tcpl"
  )

  res <- tcpl:::mc5(ae = 999L, wr = FALSE)
  expect_true(res[[1]])
  out <- res[[2]]

  expect_equal(out[m4id == 1 & hit_param == "loec", hit_val], 10)
  expect_equal(out[m4id == 1 & hit_param == "top", hit_val], 50)
  expect_equal(out[m4id == 2 & hit_param == "loec", hit_val], 10)
  expect_equal(out[m4id == 2 & hit_param == "top", hit_val], -50)
  expect_equal(out[m4id == 3 & hit_param == "loec", hit_val], 10)
  expect_equal(out[m4id == 3 & hit_param == "top", hit_val], 40)
})
