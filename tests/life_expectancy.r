library(tibble)
source("lib/life_expectancy.r")

# Canada 2024/25 was recomputed from a priority-filtered schedule that retained
# four HMD age groups but lost 85+. Chiang treats the last row as open-ended,
# so the incomplete schedule incorrectly returned 93.12 instead of 81.62.
canada_hmd <- data.frame(
  age_group = c("0-14", "15-64", "65-74", "75-84", "85+"),
  deaths = c(2113.120779, 56270.450649, 60784.612057, 91626.102229, 119482.142857),
  population = c(6127233.255082, 26751604.322117, 4543119.533299, 2636928.093382, 945074.384893)
)

canada_without_85_plus <- canada_hmd[1:4, ]
stopifnot(is.na(calculate_e0(canada_without_85_plus, annualize = FALSE)))
expect_close <- function(actual, expected) {
  stopifnot(isTRUE(all.equal(actual, expected, tolerance = 1e-8)))
}
expect_close(calculate_e0(canada_hmd, annualize = FALSE), 81.62)
stopifnot(is.na(calculate_e0(canada_hmd[-1, ], annualize = FALSE)))

canada_with_middle_gap <- canada_hmd[c(1, 2, 4, 5), ]
stopifnot(is.na(calculate_e0(canada_with_middle_gap, annualize = FALSE)))

incomplete_all_ages <- calculate_le_all_ages(
  canada_without_85_plus,
  annualize = FALSE
)
stopifnot(nrow(incomplete_all_ages) == 4)
stopifnot(all(is.na(incomplete_all_ages$le)))
stopifnot(all(
  incomplete_all_ages$le_unavailable_reason
    == "incomplete_age_schedule"
))

complete_all_ages <- calculate_le_all_ages(canada_hmd, annualize = FALSE)
expect_close(complete_all_ages$le[1], 81.62)

gapped_all_ages <- calculate_le_all_ages(
  canada_with_middle_gap,
  annualize = FALSE
)
stopifnot(all(is.na(gapped_all_ages$le)))
stopifnot(all(gapped_all_ages$le_unavailable_reason == "incomplete_age_schedule"))

cat("Life expectancy terminal-age regression checks passed.\n")
