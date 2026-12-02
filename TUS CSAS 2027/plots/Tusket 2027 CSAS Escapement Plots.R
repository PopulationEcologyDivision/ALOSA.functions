#### making plots for total daily escapement for all years
library(tidyverse)
library(patchwork)
source("~/git/ALOSA.functions/TUS CSAS 2027/tus27 data setup.R")
setwd("~/git/ALOSA.functions/TUS CSAS 2027/plots")

years <- c(14, 15, 19, 21, 22, 23, 24, 25)

# ==========================================
# GLOBAL X-AXIS LIMITS
# ==========================================

all_datasets <- c(
  paste0("awcount", years),
  paste0("bbcount", years)
)

global_xmin <- min(
  sapply(all_datasets, function(x)
    min(
      as.numeric(as.character(get(x)$dayofyear)),
      na.rm = TRUE
    )
  )
)

global_xmax <- max(
  sapply(all_datasets, function(x)
    max(
      as.numeric(as.character(get(x)$dayofyear)),
      na.rm = TRUE
    )
  )
)

# ==========================================
# GLOBAL ALEWIFE Y LIMIT
# ==========================================

aw_datasets <- paste0("awcount", years)

aw_ymax <- max(
  sapply(aw_datasets, function(x)
    max(get(x)$chigh, na.rm = TRUE)
  )
)

# ==========================================
# GLOBAL BLUEBACK Y LIMIT
# ==========================================

bb_datasets <- paste0("bbcount", years)

bb_ymax <- max(
  sapply(bb_datasets, function(x)
    max(get(x)$chigh, na.rm = TRUE)
  )
)

# ==========================================
# YEARLY FIGURES
# ==========================================

for (yr in years) {
  
  aw <- get(paste0("awcount", yr))
  bb <- get(paste0("bbcount", yr))
  
  aw$dayofyear <- as.numeric(as.character(aw$dayofyear))
  bb$dayofyear <- as.numeric(as.character(bb$dayofyear))
  
  year_num <- 2000 + yr
  
  april_start <- as.numeric(
    as.Date(paste0(year_num, "-04-01")) -
      as.Date(paste0(year_num, "-01-01"))
  ) + 1
  
  may_start <- as.numeric(
    as.Date(paste0(year_num, "-05-01")) -
      as.Date(paste0(year_num, "-01-01"))
  ) + 1
  
  june_start <- as.numeric(
    as.Date(paste0(year_num, "-06-01")) -
      as.Date(paste0(year_num, "-01-01"))
  ) + 1
  
  july_start <- as.numeric(
    as.Date(paste0(year_num, "-07-01")) -
      as.Date(paste0(year_num, "-01-01"))
  ) + 1
  
  month_bands <- data.frame(
    xmin = c(april_start, june_start),
    xmax = c(may_start, july_start),
    ymin = -Inf,
    ymax = Inf
  )
  # -----------------------
  # ALEWIFE PANEL
  # -----------------------
  
  p_aw <- ggplot(aw, aes(dayofyear, total)) +
   geom_vline(
      xintercept = c(april_start, may_start, june_start),
      colour = "grey70",
      linetype = 2
    )+
    geom_ribbon(
      aes(
        ymin = clow,
        ymax = chigh
      ),
      fill = "firebrick",
      alpha = 0.25
    ) +
    geom_line(
      colour = "firebrick4",
      linewidth = 1
    ) +
    scale_x_continuous(
      limits = c(global_xmin, global_xmax),
      breaks = seq(global_xmin, global_xmax, by = 7)
    ) +
    scale_y_continuous(
      limits = c(0, aw_ymax)
    ) +
    labs(
      title = "Alewife",
      y = "Number of Fish",
      x = NULL
    ) +
    theme_classic() +
    theme(
      plot.title = element_text(face = "bold"),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank()
    )
  
  # -----------------------
  # BLUEBACK PANEL
  # -----------------------
  
  p_bb <- ggplot(bb, aes(dayofyear, total)) +
    geom_vline(
      xintercept = c(april_start, may_start, june_start),
      colour = "grey70",
      linetype = 2
    )+
    geom_ribbon(
      aes(
        ymin = clow,
        ymax = chigh
      ),
      fill = "steelblue",
      alpha = 0.25
    ) +
    geom_line(
      colour = "steelblue4",
      linewidth = 1
    ) +
    scale_x_continuous(
      limits = c(global_xmin, global_xmax),
      breaks = seq(global_xmin, global_xmax, by = 7)
    ) +
    scale_y_continuous(
      limits = c(0, bb_ymax)
    ) +
    labs(
      title = "Blueback Herring",
      y = "Number of Fish",
      x = NULL
    ) +
    theme_classic() +
    theme(
      plot.title = element_text(face = "bold"),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank()
    )
  
  # -----------------------
  # RELATIVE PROPORTIONS
  # -----------------------
  
  prop <- full_join(
    aw %>% select(dayofyear, aw_total = total),
    bb %>% select(dayofyear, bb_total = total),
    by = "dayofyear"
  ) %>%
    mutate(
      aw_total = ifelse(is.na(aw_total), 0, aw_total),
      bb_total = ifelse(is.na(bb_total), 0, bb_total),
      total_run = aw_total + bb_total
    ) %>%
    filter(total_run > 0) %>%
    mutate(
      Alewife = aw_total / total_run,
      `Blueback Herring` = bb_total / total_run
    ) %>%
    pivot_longer(
      cols = c(Alewife, `Blueback Herring`),
      names_to = "Species",
      values_to = "Proportion"
    )
  
  p_prop <- ggplot(
    prop,
    aes(
      x = dayofyear,
      y = Proportion,
      colour = Species
    )
  )+ geom_vline(
      xintercept = c(april_start, may_start, june_start),
      colour = "grey70",
      linetype = 2
    )+
    geom_line(linewidth = 1) +
    geom_hline(
      yintercept = 0.5,
      linetype = 2,
      colour = "grey50"
    ) +
    scale_colour_manual(
      values = c(
        "Alewife" = "firebrick",
        "Blueback Herring" = "steelblue"
      )
    ) +
    scale_y_continuous(
      limits = c(0, 1)
    ) +
    scale_x_continuous(
      limits = c(global_xmin, global_xmax),
      breaks = seq(global_xmin, global_xmax, by = 7)
    ) +
    labs(
      title = "Relative Species Proportion",
      y = "Proportion",
      x = "Day of Year",
      colour = NULL
    ) +
    theme_classic() +
    theme(
      plot.title = element_text(face = "bold"),
      axis.text.x = element_text(
        angle = 90,
        vjust = 0.5,
        hjust = 1
      ),
      legend.position = "bottom"
    )
  
  # -----------------------
  # COMBINE PANELS
  # -----------------------
  
  final_plot <-
    p_aw /
    p_bb /
    p_prop +
    plot_layout(
      heights = c(3, 3, 1)
    ) +
    plot_annotation(
      title = 2000 + yr
    )
  
  ggsave(
    filename = paste0("Alosa_", 2000 + yr, ".png"),
    plot = final_plot,
    width = 10,
    height = 10,
    dpi = 300
  )
}

# ==========================================
# 2026 PLOT
# ==========================================

year_num <- 2026

april_start <- as.numeric(
  as.Date(paste0(year_num, "-04-01")) -
    as.Date(paste0(year_num, "-01-01"))
) + 1

may_start <- as.numeric(
  as.Date(paste0(year_num, "-05-01")) -
    as.Date(paste0(year_num, "-01-01"))
) + 1

june_start <- as.numeric(
  as.Date(paste0(year_num, "-06-01")) -
    as.Date(paste0(year_num, "-01-01"))
) + 1


vd <- vdcount26

vd$dayofyear <- as.numeric(as.character(vd$dayofyear))

p26 <- ggplot(vd, aes(dayofyear, total)) +
  geom_vline(
    xintercept = c(april_start, may_start, june_start),
    colour = "grey70",
    linewidth = 0.5,
    linetype = "dashed"
  ) +
  geom_ribbon(
    aes(
      ymin = clow,
      ymax = chigh
    ),
    fill = "purple",
    alpha = 0.25
  ) +
  geom_line(
    colour = "purple4",
    linewidth = 1
  ) +
  scale_x_continuous(
    limits = c(global_xmin, global_xmax),
    breaks = seq(
      global_xmin,
      global_xmax,
      by = 7
    )
  ) +
  labs(
    title = "Alosa spp. 2026",
    x = "Day of Year",
    y = "Number of Fish"
  ) +
  theme_classic() +
  theme(
    axis.text.x = element_text(
      angle = 90,
      hjust = 1,
      vjust = 0.5
    )
  )

ggsave(
  filename = "Alosa_2026_single_species.png",
  plot = p26,
  width = 10,
  height = 5,
  dpi = 300
)
### standard x and y 
### not points, but lines with shaded CI area
### three panes per year, alewife, bb, and proportion?
### maybe bar plots?