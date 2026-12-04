library(dplyr)
library(lubridate)

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

t0 <- ymd_hms("2024-01-01 08:00:00")

resp_row <- function(enc_id, o2_deliv_method, time) {
     tibble(
          enc_id          = enc_id,
          resp_meas_time  = time,
          o2_deliv_method = o2_deliv_method
     )
}

# ---------------------------------------------------------------------------
# Regression: 'nasotreacheal tube' typo meant real 'nasotracheal tube'
# readings never matched the IMV o2_deliv_method list and were dropped
# entirely from classification instead of counting as IMV.
# ---------------------------------------------------------------------------

test_that("nasotracheal tube is classified as IMV", {
     df <- bind_rows(
          resp_row("E001", "nasotracheal tube", t0),
          resp_row("E001", "nasotracheal tube", t0 + hours(3))
     )

     result <- classify_resp_support(df, min_ep_duration = 0, verbose = FALSE)

     expect_equal(nrow(result), 1L)
     expect_equal(as.character(result$current_support), "imv")
})

# ---------------------------------------------------------------------------
# Sanity check for the 'partial non-rebreather mask' spelling (both the
# vent_inactive and simple_o2_active lists should agree on this value)
# ---------------------------------------------------------------------------

test_that("partial non-rebreather mask is classified as simple_o2", {
     df <- bind_rows(
          resp_row("E002", "partial non-rebreather mask", t0),
          resp_row("E002", "partial non-rebreather mask", t0 + hours(3))
     )

     result <- classify_resp_support(df, min_ep_duration = 0, verbose = FALSE)

     expect_equal(nrow(result), 1L)
     expect_equal(as.character(result$current_support), "simple_o2")
})
