##Tusket FL and Weight box plots

library(tidyverse)
#source("~/git/ALOSA.functions/TUS CSAS 2027/tus27 data setup.R")
# ==============================
##### ALEWIFE
# ==============================

# Prepare data
awbiodata[awbiodata$YEAR == 2015, "WEIGHT"] <- NA
aw_plot <- awbiodata %>%
  filter(
    !is.na(YEAR),
    !is.na(SEX_ID)
  ) %>%
  mutate(
    SEX = factor(
      SEX_ID,
      levels = c(1, 2),
      labels = c("Male", "Female")
    )
  ) %>%
  filter(!is.na(SEX)) %>%
  select(YEAR, SEX, FORK_LENGTH, WEIGHT) %>%
  pivot_longer(
    cols = c(FORK_LENGTH, WEIGHT),
    names_to = "Metric",
    values_to = "Value"
  ) %>%
  filter(
    !is.na(Value),
    is.finite(Value)
  )

# Labels for facets
metric_labels <- c(
  FORK_LENGTH = "Fork Length (cm)",
  WEIGHT = "Weight (g)"
)

# Plot
aw_fl_w <- ggplot(
  aw_plot,
  aes(
    x = YEAR,
    y = Value,
    fill = SEX,
    group = interaction(YEAR, SEX)
  )
) +
  geom_boxplot(
    position = position_dodge(width = 0.8),
    width = 0.6,
    outlier.alpha = 0.3
  ) +
  facet_wrap(
    ~Metric,
    ncol = 1,
    scales = "free_y",
    labeller = labeller(Metric = metric_labels)
  ) +
  scale_x_continuous(
    breaks = seq(
      min(aw_plot$YEAR),
      max(aw_plot$YEAR),
      by = 1
    )
  ) +
  scale_fill_manual(
    values = c(
      "Male" = "gold2",
      "Female" = "forestgreen"
    )
  ) +
  labs(
    x = "Year",
    y = NULL,
    fill = "Sex"
  ) +
  theme_classic() +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.background = element_rect(fill = "grey90"),
    legend.position = "top"
  )

ggsave(
  filename = "Alewife_FL_W_box.png",
  plot = aw_fl_w,
  width = 8.5,
  height = 11,
  dpi = 300
)


# =================================
### BLOOPS
# =================================
bbbiodata[bbbiodata$YEAR == 2015, "WEIGHT"] <- NA

bb_plot <- bbbiodata %>%
  filter(
    !is.na(YEAR),
    !is.na(SEX_ID)
  ) %>%
  mutate(
    SEX = factor(
      SEX_ID,
      levels = c(1, 2),
      labels = c("Male", "Female")
    )
  ) %>%
  filter(!is.na(SEX)) %>%
  select(YEAR, SEX, FORK_LENGTH, WEIGHT) %>%
  pivot_longer(
    cols = c(FORK_LENGTH, WEIGHT),
    names_to = "Metric",
    values_to = "Value"
  ) %>%
  filter(
    !is.na(Value),
    is.finite(Value)
  )

# Labels for facets
metric_labels <- c(
  FORK_LENGTH = "Fork Length (cm)",
  WEIGHT = "Weight (g)"
)

# Plot
bb_fl_w <- ggplot(
  bb_plot,
  aes(
    x = YEAR,
    y = Value,
    fill = SEX,
    group = interaction(YEAR, SEX)
  )
) +
  geom_boxplot(
    position = position_dodge(width = 0.8),
    width = 0.6,
    outlier.alpha = 0.3
  ) +
  facet_wrap(
    ~Metric,
    ncol = 1,
    scales = "free_y",
    labeller = labeller(Metric = metric_labels)
  ) +
  scale_x_continuous(
    breaks = seq(
      min(aw_plot$YEAR),
      max(aw_plot$YEAR),
      by = 1
    )
  ) +
  scale_fill_manual(
    values = c(
      "Male" = "gold2",
      "Female" = "forestgreen"
    )
  ) +
  labs(
    x = "Year",
    y = NULL,
    fill = "Sex"
  ) +
  theme_classic() +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.background = element_rect(fill = "grey90"),
    legend.position = "top"
  )

ggsave(
  filename = "Bloops_FL_W_box.png",
  plot = bb_fl_w,
  width = 8.5,
  height = 11,
  dpi = 300
)
