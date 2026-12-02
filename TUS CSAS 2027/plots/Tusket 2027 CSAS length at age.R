library(dplyr)
library(tidyr)
library(ggplot2)

if (!exists("agedata") || !exists("awbiodata")) {
  stop("Run 'tus27 data setup.R' first to create agedata and awbiodata.")
}

matched_age_bio <- agedata %>%
  transmute(
    YEAR = as.integer(YEAR),
    FISH_ID,
    CURRENT_AGE,
    AGE_AT_FIRST_SPAWN
  ) %>%
  inner_join(
    awbiodata %>% transmute(
      YEAR = as.integer(YEAR),
      FISH_ID,
      FORK_LENGTH,
      WEIGHT,
      weighting
    ),
    by = c("YEAR", "FISH_ID"),
    relationship = "one-to-one"
  ) %>%
  filter(
    !is.na(CURRENT_AGE),
    !is.na(FORK_LENGTH) | !is.na(WEIGHT)
  )

weighted_mean_safe <- function(value, weight) {
  valid <- !is.na(value) & !is.na(weight) & weight > 0
  if (!any(valid)) return(NA_real_)
  sum(value[valid] * weight[valid]) / sum(weight[valid])
}

weighted_sd_safe <- function(value, weight) {
  valid <- !is.na(value) & !is.na(weight) & weight > 0
  if (sum(valid) < 2) return(NA_real_)

  value <- value[valid]
  weight <- weight[valid]
  weighted_mean <- sum(weight * value) / sum(weight)

  sqrt(
    sum(weight * (value - weighted_mean)^2) /
      (sum(weight) - sum(weight^2) / sum(weight))
  )
}

age_length_weight_summary <- matched_age_bio %>%
  group_by(YEAR, CURRENT_AGE) %>%
  summarise(
    n = n(),
    Mean_length_cm = weighted_mean_safe(FORK_LENGTH, weighting),
    SD_length_cm = weighted_sd_safe(FORK_LENGTH, weighting),
    Mean_weight_g = weighted_mean_safe(WEIGHT, weighting),
    SD_weight_g = weighted_sd_safe(WEIGHT, weighting),
    Length_n = sum(!is.na(FORK_LENGTH)),
    Weight_n = sum(!is.na(WEIGHT)),
    .groups = "drop"
  ) %>%
  arrange(YEAR, CURRENT_AGE)

plot_data <- bind_rows(
  age_length_weight_summary %>%
    transmute(
      YEAR,
      CURRENT_AGE,
      Age = factor(CURRENT_AGE),
      Metric = factor("Mean fork length (cm)", levels = c("Mean fork length (cm)", "Mean weight (g)")),
      Mean = Mean_length_cm,
      SD = SD_length_cm
    ),
  age_length_weight_summary %>%
    transmute(
      YEAR,
      CURRENT_AGE,
      Age = factor(CURRENT_AGE),
      Metric = factor("Mean weight (g)", levels = c("Mean fork length (cm)", "Mean weight (g)")),
      Mean = Mean_weight_g,
      SD = SD_weight_g
    )
)

set.seed(42)
jitter_lookup <- plot_data %>%
  distinct(YEAR, Age) %>%
  mutate(Jitter_offset = runif(n(), min = -0.18, max = 0.18))

plot_data <- plot_data %>%
  left_join(jitter_lookup, by = c("YEAR", "Age")) %>%
  mutate(x_jitter = YEAR + Jitter_offset)

length_weight_age_plot <- ggplot(
  plot_data,
  aes(x = x_jitter, y = Mean, colour = Age, group = Age)
) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2.5) +
  geom_errorbar(
    aes(ymin = Mean - SD, ymax = Mean + SD),
    width = 0.15,
    linewidth = 0.5,
    alpha = 0.7
  ) +
  facet_wrap(~Metric, ncol = 1, scales = "free_y") +
  scale_x_continuous(breaks = 2014:2025) +
  labs(
    x = "Year",
    y = NULL,
    colour = "Age"
  ) +
  theme_classic(base_size = 12) +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(face = "bold"),
    legend.position = "right",
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(age_length_weight_summary)
length_weight_age_plot

plot_dir <- path.expand("~/git/ALOSA.functions/TUS CSAS 2027/plots")
dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)

ggsave(
  filename = file.path(plot_dir, "Mean_length_weight_by_current_age.png"),
  plot = length_weight_age_plot,
  width = 8,
  height = 8,
  dpi = 300
)
