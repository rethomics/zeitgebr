context("periodogram")

test_that("periodogram works in normal conditions", {
  data(dams_sample)
  n_ids <- uniqueN(dams_sample[, id])
  expected_cols <- c("id", "period", "power", "p_value", "signif_threshold")

  methods <- list(ac = ac_periodogram,
                  ls = ls_periodogram,
                  chi_sq = chi_sq_periodogram,
                  fourier = fourier_periodogram)

  for (m in names(methods)) {
    pdt <- periodogram(activity, dams_sample, FUN = methods[[m]])
    expect_s3_class(pdt, "behavr")
    expect_true(all(expected_cols %in% names(pdt)), info = m)
    expect_equal(uniqueN(pdt[, id]), n_ids, info = m)
    expect_true(all(pdt[, period] >= hours(16) - hours(0.5) &
                    pdt[, period] <= hours(32) + hours(0.5)), info = m)
    expect_false(anyNA(pdt[, power]), info = m)
    # rejoin with metadata still works
    expect_true("period_group" %in% names(rejoin(pdt)), info = m)
  }
})


test_that("periodogram warns when id have no data", {
  data(dams_sample)

  dams_sample2 <- copy(dams_sample)
  dams_sample2[id == "2017-01-16 08:00:00|dams_sample.txt|01", activity := 1]
  dams_sample2[id == "2017-01-16 08:00:00|dams_sample.txt|01"]

  reg_data_nval <- dams_sample2[, .(n_val =length(unique(activity))),
                                by = c(data.table::key(dams_sample2))]

  expect_warning(
            periodogram(activity, dams_sample2, FUN=chi_sq_periodogram),
            "2017-01-16 08:00:00\\|dams_sample\\.txt\\|01")

})



# https://github.com/rethomics/ggetho/issues/32
test_that("periodogram runs when the is not named `id`", {
  data(dams_sample)
  dams_sample2 <- copy(dams_sample)
  dams_sample2[id == "2017-01-16 08:00:00|dams_sample.txt|01", activity := 1]
  dams_sample2[id == "2017-01-16 08:00:00|dams_sample.txt|01"]

  setnames(dams_sample2, 'id', 'ID')
  m <- dams_sample2[meta = TRUE]
  setnames(m, 'id', 'ID')
  dams_sample2 <- behavr(dams_sample2, m)


  reg_data_nval <- dams_sample2[, .(n_val =length(unique(activity))),
                                by = c(data.table::key(dams_sample2))]

  expect_warning(
    periodogram(activity, dams_sample2, FUN=chi_sq_periodogram),
    "2017-01-16 08:00:00\\|dams_sample\\.txt\\|01")
})



test_that("periodogram removes constant individuals from the output", {
  data(dams_sample)
  bad <- c("2017-01-16 08:00:00|dams_sample.txt|01",
           "2017-01-16 08:00:00|dams_sample.txt|02")
  dams_sample2 <- copy(dams_sample)
  dams_sample2[id %in% bad, activity := 1]

  w <- NULL
  pdt <- withCallingHandlers(
    periodogram(activity, dams_sample2, FUN = chi_sq_periodogram),
    warning = function(cnd){w <<- conditionMessage(cnd); invokeRestart("muffleWarning")})
  # one warning listing each removed individual on its own line
  expect_match(w, paste(gsub("([.|])", "\\\\\\1", bad), collapse = "\n"))
  expect_false(any(pdt[, unique(id)] %in% bad))
  expect_equal(uniqueN(pdt[, id]), uniqueN(dams_sample[, id]) - 2)
  expect_false(anyNA(pdt[, power]))
})


test_that("spectrogram removes constant individuals and keeps time origins", {
  data(dams_sample)
  ids <- dams_sample[, unique(id)][1:3]
  dams_sample2 <- dams_sample[id %in% ids]
  dams_sample2[id == ids[1], activity := 1]
  # shift one individual so time origins differ between individuals
  dams_sample2[id == ids[3], t := t + hours(5)]

  expect_warning(
    spect <- spectrogram(activity, dams_sample2),
    "only one unique value")
  expect_setequal(spect[, unique(id)], ids[2:3])
  t0 <- as.data.table(dams_sample2)[, .(t0_data = min(t)), by = id]
  spect_t0 <- as.data.table(spect)[, .(t0_spect = min(t)), by = id]
  both <- merge(spect_t0, t0, by = "id")
  # each individual's spectrogram starts where its own data start
  expect_equal(both[, t0_spect - t0_data], c(0, 0), tolerance = hours(1))
})
