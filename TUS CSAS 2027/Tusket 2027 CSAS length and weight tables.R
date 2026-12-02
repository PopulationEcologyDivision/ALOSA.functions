library(dplyr)
library(tidyr)

if (!exists("awbiodata") || !exists("bbbiodata")) {
  stop("Run 'tus27 data setup.R' first to create awbiodata and bbbiodata.")
}

summarise_biodata <- function(biodata) {
  weighted_mean <- function(x, w) {
    valid <- !is.na(x) & !is.na(w) & w > 0
    if (!any(valid)) return(NA_real_)
    sum(w[valid] * x[valid], na.rm = TRUE) / sum(w[valid], na.rm = TRUE)
  }

  weighted_variance <- function(x, w) {
    valid <- !is.na(x) & !is.na(w) & w > 0
    if (sum(valid) < 2) return(NA_real_)

    x <- x[valid]
    w <- w[valid]

    sum_w <- sum(w)
    weighted_mean_x <- sum(w * x) / sum_w

    # Unbiased weighted variance for frequency weights
    numerator <- sum(w * (x - weighted_mean_x)^2)
    effective_denominator <- sum_w - sum(w^2) / sum_w

    if (effective_denominator <= 0) return(NA_real_)
    numerator / effective_denominator
  }

  biodata %>%
    filter(
      !is.na(YEAR),
      !is.na(SEX_ID),
      !is.na(weighting)
    ) %>%
    mutate(
      Sex = factor(
        SEX_ID,
        levels = c(1, 2),
        labels = c("Male", "Female")
      )
    ) %>%
    filter(!is.na(Sex)) %>%
    group_by(Year = YEAR, Sex) %>%
    summarise(
      n = n(),
      Length_n = sum(!is.na(FORK_LENGTH)),
      Length_mean_cm = weighted_mean(FORK_LENGTH, weighting),
      Length_var_cm2 = weighted_variance(FORK_LENGTH, weighting),
      Length_min_cm = min(FORK_LENGTH, na.rm = TRUE),
      Length_max_cm = max(FORK_LENGTH, na.rm = TRUE),
      Weight_n = sum(!is.na(WEIGHT)),
      Weight_mean_g = weighted_mean(WEIGHT, weighting),
      Weight_var_g2 = weighted_variance(WEIGHT, weighting),
      Weight_min_g = min(WEIGHT, na.rm = TRUE),
      Weight_max_g = max(WEIGHT, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      across(
        c(Length_mean_cm, Length_var_cm2, Length_min_cm, Length_max_cm,
          Weight_mean_g, Weight_var_g2, Weight_min_g, Weight_max_g),
        ~round(.x, 2)
      )
    ) %>%
    arrange(Year, Sex)
}

alewife_length_weight_summary <- summarise_biodata(awbiodata)
blueback_length_weight_summary <- summarise_biodata(bbbiodata)

print("Alewife length and weight summary:")
print(alewife_length_weight_summary)

print("Blueback Herring length and weight summary:")
print(blueback_length_weight_summary)

output_dir <- path.expand("~/git/ALOSA.functions/TUS CSAS 2027")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

write.csv(
  alewife_length_weight_summary,
  file = file.path(output_dir, "Tusket_alewife_length_weight_summary.csv"),
  row.names = FALSE,
  na = ""
)

write.csv(
  blueback_length_weight_summary,
  file = file.path(output_dir, "Tusket_blueback_length_weight_summary.csv"),
  row.names = FALSE,
  na = ""
)
