test_that("clean_meds keeps all matching stay windows, including shared endpoints", {
     origin <- as.POSIXct("2000-01-01", tz = "UTC")
     meds <- dplyr::tibble(
          mrn = "synthetic",
          enc_id = c(rep("a", 7), "b"),
          taken_time = origin + c(-1, 0, 1, 2, 3, 4, NA, 2),
          med_name = "synthetic", result = "given", dose = 1, dose_unit = "units",
          frequency = "once", route = "iv", infusion_rate = NA_real_
     )
     windows <- dplyr::tibble(
          enc_id = c("a", "b", "a", "a", "a", "a"),
          bounds = lubridate::interval(
               origin + c(0, 2, 9, 4, 2, NA),
               origin + c(2, 2, 10, 2, 2, NA)
          )
     )

     result <- clean_meds(meds, medlist = NA, time_limits = windows)

     # The second stay of a has no doses. The third is a reversed interval.
     expected <- c("a#1" = 3, "a#3" = 3, "a#4" = 1, "b#1" = 1)
     expect_equal(nrow(result), length(expected))
     expect_setequal(result$enc_id, names(expected))
     expect_equal(result$cumul_dose_synthetic_flat_dose, unname(expected[result$enc_id]))
})
