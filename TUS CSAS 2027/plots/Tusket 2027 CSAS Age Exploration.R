library(dplyr)
library(tidyr)
library(ggplot2)

if (!exists("agedata") || !is.data.frame(agedata)) {
  stop("agedata object was not found. Run 'tus27 data setup.R' first.")
}

age_plot_data <- agedata %>%
  filter(
    !is.na(YEAR),
    !is.na(CURRENT_AGE)
  ) %>%
  mutate(
    YEAR = factor(YEAR, levels = sort(unique(YEAR))),
    Age = factor(CURRENT_AGE)
  )

min_age <- min(as.integer(levels(age_plot_data$Age)), na.rm = TRUE)
max_age <- max(as.integer(levels(age_plot_data$Age)), na.rm = TRUE)
age_values <- seq(min_age, max_age)

age_plot_data <- age_plot_data %>%
  mutate(Age = factor(CURRENT_AGE, levels = age_values)) %>%
  count(YEAR, Age, name = "N") %>%
  tidyr::complete(
    YEAR,
    Age,
    fill = list(N = 0)
  ) %>%
  group_by(YEAR) %>%
  mutate(Proportion = if (sum(N) > 0) N / sum(N) else 0) %>%
  ungroup()

sample_sizes <- age_plot_data %>%
  group_by(YEAR) %>%
  summarise(n = sum(N), .groups = "drop") %>%
  filter(n > 0)

age_colours <- setNames(
  hcl.colors(length(age_values), palette = "Zissou 1"),
  as.character(age_values)
)

age_stacked_plot <- ggplot(
  age_plot_data,
  aes(x = YEAR, y = Proportion, fill = Age)
) +
  geom_col(width = 0.75, colour = "white", linewidth = 0.2) +
  geom_text(
    data = sample_sizes,
    aes(x = YEAR, y = 1.03, label = paste0("n=", n)),
    inherit.aes = FALSE,
    size = 3,
    vjust = 0
  ) +
  scale_y_continuous(limits = c(0, 1.08), breaks = seq(0, 1, 0.2)) +
  scale_fill_manual(values = age_colours, drop = TRUE) +
  labs(x = "Year", y = "Proportion", fill = "Age") +
  theme_classic(base_size = 12) +
  theme(
    legend.position = "right",
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

age_stacked_plot

plot_dir <- path.expand("~/git/ALOSA.functions/TUS CSAS 2027/plots")
dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)

ggsave(
  filename = file.path(plot_dir, "Age_composition_by_year.png"),
  plot = age_stacked_plot,
  width = 9,
  height = 7,
  dpi = 300
)

#==============
## Age at first spawn table
#==============
age_at_first_spawn_table <- agedata %>%
  filter(
    !is.na(YEAR),
    !is.na(CURRENT_AGE),
    !is.na(AGE_AT_FIRST_SPAWN)
  ) %>%
  mutate(
    YEAR = as.integer(YEAR),
    CURRENT_AGE = as.integer(CURRENT_AGE),
    AGE_AT_FIRST_SPAWN = as.integer(AGE_AT_FIRST_SPAWN)
  ) %>%
  count(YEAR, CURRENT_AGE, AGE_AT_FIRST_SPAWN, name = "N") %>%
  tidyr::pivot_wider(
    names_from = AGE_AT_FIRST_SPAWN,
    values_from = N,
    values_fill = 0,
    names_prefix = "Age_at_first_spawn_"
  ) %>%
  arrange(YEAR, CURRENT_AGE)

print(age_at_first_spawn_table)

write.csv(
  age_at_first_spawn_table,
  file = file.path(plot_dir, "Age_at_first_spawn_by_year.csv"),
  row.names = FALSE
)
