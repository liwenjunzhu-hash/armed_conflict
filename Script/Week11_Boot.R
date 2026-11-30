library(dplyr)

conflict <- read.csv(
  "https://raw.githubusercontent.com/liwenjunzhu-hash/armed_conflict/refs/heads/main/Data/raw/conflict.csv"
)

conflict2016 <- conflict |>
  filter(year == 2016) |>
  group_by(iso) |>
  summarise(
    armed_conflict = as.integer(sum(best, na.rm = TRUE) >= 25),
    .groups = "drop"
  )

data2017 <- finaldata |>
  filter(year == 2017, !is.na(maternal_mortality)) |>
  select(-armed_conflict) |>
  left_join(conflict2016, by = "iso") |>
  mutate(armed_conflict = coalesce(armed_conflict, 0L))

data2017 |>
  group_by(armed_conflict) |>
  summarise(
    n = n(),
    median.maternal_mortality = median(maternal_mortality)
  )

# Use finaldata and conflict2016 from the Slide 4 setup
data2017_all <- finaldata |>
  filter(year == 2017) |>
  select(-armed_conflict) |>
  left_join(conflict2016, by = "iso") |>
  mutate(armed_conflict = coalesce(armed_conflict, 0L))

bootstrap_ci <- function(outcome) {
  data <- data2017_all |>
    filter(!is.na(.data[[outcome]]))

  with_conflict <- data[[outcome]][data$armed_conflict == 1]
  without_conflict <- data[[outcome]][data$armed_conflict == 0]

  set.seed(2024)
  boot_diffs <- replicate(1000, {
    median(sample(with_conflict, replace = TRUE)) -
      median(sample(without_conflict, replace = TRUE))
  })

  c(
    difference = median(with_conflict) - median(without_conflict),
    quantile(boot_diffs, c(0.025, 0.975))
  )
}

outcomes <- c("infant_mortality", "under5_mortality", "neonatal_mortality")
t(sapply(outcomes, bootstrap_ci))