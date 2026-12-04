library(dplyr)
library(lubridate)
library(ggplot2)

count_years <- 2014:2026

count_date <- function(count_data, year) {
  if ("date" %in% names(count_data) && !all(is.na(count_data$date))) {
    return(as.Date(count_data$date))
  }

  make_date(
    year = if ("year" %in% names(count_data)) as.integer(count_data$year) else year,
    month = count_data$mon,
    day = count_data$day
  )
}

season_start_month <- 3
season_start_day <- 15
season_end_month <- 5
season_end_day <- 26
season_end_hour <- 8
may26_hour_fraction <- season_end_hour / 24

total_fishing_season <- c()
alewife_fishing_season <- c()
blueback_fishing_season <- c()
alewife_percent_fishing_season <- c()
blueback_percent_fishing_season <- c()

for (year in count_years) {
  year_suffix <- substr(as.character(year), 3, 4)
  aw_name <- paste0("awcount", year_suffix)
  bb_name <- paste0("bbcount", year_suffix)

  if (!exists(aw_name) || !exists(bb_name)) {
    next
  }

  aw_count <- get(aw_name) %>%
    mutate(Date = count_date(., year))

  bb_count <- get(bb_name) %>%
    mutate(Date = count_date(., year))
  
  aw_full <- sum(as.numeric(aw_count$total), na.rm = TRUE)
  bb_full <- sum(as.numeric(bb_count$total), na.rm = TRUE)
  
 

  season_start <- make_date(year, season_start_month, season_start_day)
  season_end <- make_date(year, season_end_month, season_end_day)

  aw_season <- aw_count %>%
    mutate(
      Season_total = if_else(
        Date >= season_start & Date < season_end,
        total,
        if_else(Date == season_end, total * may26_hour_fraction, 0)
      )
    ) %>%
    summarise(Total = sum(Season_total, na.rm = TRUE)) %>%
    pull(Total)

  bb_season <- bb_count %>%
    mutate(
      Season_total = if_else(
        Date >= season_start & Date < season_end,
        total,
        if_else(Date == season_end, total * may26_hour_fraction, 0)
      )
    ) %>%
    summarise(Total = sum(Season_total, na.rm = TRUE)) %>%
    pull(Total)

  combined_season <- aw_season + bb_season

  total_fishing_season[as.character(year)] <- combined_season
  alewife_fishing_season[as.character(year)] <- aw_season
  blueback_fishing_season[as.character(year)] <- bb_season

  alewife_percent_fishing_season[as.character(year)] <- if (combined_season > 0) {
    100 * aw_season / combined_season
  } else {
    NA_real_
  }

  blueback_percent_fishing_season[as.character(year)] <- if (combined_season > 0) {
    100 * bb_season / combined_season
  } else {
    NA_real_
  }
}

print(total_fishing_season)
print(alewife_fishing_season)
print(blueback_fishing_season)
print(alewife_percent_fishing_season)
print(blueback_percent_fishing_season)

if (!exists("catch")) {
  stop("The catch object was not found. Load or pull the MARFIS catch data first.")
}

catch_with_date <- catch %>%
  filter(
    RIVERNAME_CLEANED == "TUSKET",
    YEAR %in% count_years
  ) %>%
  mutate(
    YEAR = as.integer(YEAR),
    Date = if ("FV_DATE_FISHED" %in% names(.)) {
      as.Date(FV_DATE_FISHED)
    } else {
      make_date(YEAR, MONTH, DAY)
    },
    Weight_kg = case_when(
      toupper(MEASUREMENT_UNIT) == "KILOGRAMS" ~ as.numeric(FV_WEIGHT),
      toupper(MEASUREMENT_UNIT) == "POUNDS" ~ as.numeric(FV_WEIGHT) / 2.2046226218,
      TRUE ~ NA_real_
    )
  ) %>%
  filter(
    !is.na(Date),
    !is.na(Weight_kg)
  )

blueback_lag_catch <- tibble()
blueback_lag_percent <- tibble()

lag_days <- 0:9

for (lag in lag_days) {
  for (year in count_years) {
    year_suffix <- substr(as.character(year), 3, 4)
    aw_name <- paste0("awcount", year_suffix)
    bb_name <- paste0("bbcount", year_suffix)

    if (!exists(aw_name) || !exists(bb_name)) {
      next
    }

    aw_count <- get(aw_name) %>%
      mutate(Date = count_date(., year))

    bb_count <- get(bb_name) %>%
      mutate(Date = count_date(., year))

    season_start <- make_date(year, 3, 15) + lag
    season_end <- make_date(year, 5, 26) + lag

    aw_season <- aw_count %>%
      mutate(
        Season_total = case_when(
          Date >= season_start & Date < season_end ~ as.numeric(total),
          TRUE ~ 0
        )
      ) %>%
      summarise(Total = sum(Season_total, na.rm = TRUE)) %>%
      pull(Total)

    bb_season <- bb_count %>%
      mutate(
        Season_total = case_when(
          Date >= season_start & Date < season_end ~ as.numeric(total),
          TRUE ~ 0
        )
      ) %>%
      summarise(Total = sum(Season_total, na.rm = TRUE)) %>%
      pull(Total)

    aw_season_low <- aw_count %>%
      mutate(Season_total = case_when(
        Date >= season_start & Date < season_end ~ as.numeric(clow),
        TRUE ~ 0
      )) %>%
      summarise(Total = sum(Season_total, na.rm = TRUE)) %>% pull(Total)

    aw_season_high <- aw_count %>%
      mutate(Season_total = case_when(
        Date >= season_start & Date < season_end ~ as.numeric(chigh),
        TRUE ~ 0
      )) %>%
      summarise(Total = sum(Season_total, na.rm = TRUE)) %>% pull(Total)

    bb_season_low <- bb_count %>%
      mutate(Season_total = case_when(
        Date >= season_start & Date < season_end ~ as.numeric(clow),
        TRUE ~ 0
      )) %>%
      summarise(Total = sum(Season_total, na.rm = TRUE)) %>% pull(Total)

    bb_season_high <- bb_count %>%
      mutate(Season_total = case_when(
        Date >= season_start & Date < season_end ~ as.numeric(chigh),
        TRUE ~ 0
      )) %>%
      summarise(Total = sum(Season_total, na.rm = TRUE)) %>% pull(Total)

    combined_season <- aw_season + bb_season

    if (combined_season <= 0) {
      next
    }

    aw_percent <- 100 * aw_season / combined_season
    bb_percent <- 100 * bb_season / combined_season

    aw_percent_low <- 100 * aw_season_low / pmax(aw_season_low + bb_season_high, 1)
    aw_percent_high <- 100 * aw_season_high / pmax(aw_season_high + bb_season_low, 1)

    bb_percent_low <- 100 * bb_season_low / pmax(bb_season_low + aw_season_high, 1)
    bb_percent_high <- 100 * bb_season_high / pmax(bb_season_high + aw_season_low, 1)

    aw_percent_low <- pmin(pmax(aw_percent_low, 0), 100)
    aw_percent_high <- pmin(pmax(aw_percent_high, 0), 100)
    bb_percent_low <- pmin(pmax(bb_percent_low, 0), 100)
    bb_percent_high <- pmin(pmax(bb_percent_high, 0), 100)

    blueback_lag_percent <- bind_rows(
      blueback_lag_percent,
      tibble(
        Lag = lag,
        YEAR = year,
        Alewife_percent = aw_percent,
        Blueback_percent = bb_percent,
        Alewife_percent_low = aw_percent_low,
        Alewife_percent_high = aw_percent_high,
        Blueback_percent_low = bb_percent_low,
        Blueback_percent_high = bb_percent_high
      )
    )

    season_catch_kg <- catch_with_date %>%
      filter(YEAR == year, Date >= season_start, Date <= season_end) %>%
      summarise(Total_kg = sum(Weight_kg, na.rm = TRUE)) %>%
      pull(Total_kg)

    blueback_lag_catch <- bind_rows(
      blueback_lag_catch,
      tibble(
        Lag = lag,
        Lag_label = paste0(lag, " day"),
        YEAR = year,
        Alewife_count = aw_season,
        Alewife_catch_kg = season_catch_kg * aw_percent / 100,
        Alewife_percent = aw_percent,
        Blueback_count = bb_season,
        Blueback_catch_kg = season_catch_kg * bb_percent / 100,
        Blueback_percent = bb_percent
      )
    )
  }
}

blueback_lag_catch <- blueback_lag_catch %>%
  mutate(
    Blueback_exploitation_rate = ifelse(
      (Blueback_count + Blueback_catch_kg) > 0,
      Blueback_catch_kg / (Blueback_count + Blueback_catch_kg), NA_real_
    ),
    Alewife_exploitation_rate = ifelse(
      (Alewife_count + Alewife_catch_kg) > 0,
      Alewife_catch_kg / (Alewife_count + Alewife_catch_kg), NA_real_
    )
  )

print(blueback_lag_percent)
print(blueback_lag_catch)

#============================================================
# Bootstrapped confidence intervals (final consolidated implementation)
#============================================================
set.seed(2026)

lag_days_boot <- 0:9
blueback_boot_results <- tibble()

bootstrap_lag_summary <- function(aw_count, bb_count,
                                  season_start, season_end,
                                  season_catch_kg,
                                  n_boot = 5000) {
  aw_data <- aw_count %>%
    filter(Date >= season_start & Date < season_end) %>%
    transmute(
      total = as.numeric(total),
      low = pmax(pmin(as.numeric(clow), as.numeric(total)), 0),
      high = pmax(as.numeric(chigh), as.numeric(total))
    )

  bb_data <- bb_count %>%
    filter(Date >= season_start & Date < season_end) %>%
    transmute(
      total = as.numeric(total),
      low = pmax(pmin(as.numeric(clow), as.numeric(total)), 0),
      high = pmax(as.numeric(chigh), as.numeric(total))
    )

  aw_full_data <- aw_count %>%
    transmute(
      total = as.numeric(total),
      low = pmax(pmin(as.numeric(clow), as.numeric(total)), 0),
      high = pmax(as.numeric(chigh), as.numeric(total))
    )
  
  bb_full_data <- bb_count %>%
    transmute(
      total = as.numeric(total),
      low = pmax(pmin(as.numeric(clow), as.numeric(total)), 0),
      high = pmax(as.numeric(chigh), as.numeric(total))
    )
  
  aw_boot <- numeric(n_boot)
  bb_boot <- numeric(n_boot)
  aw_full_boot <- numeric(n_boot)
  bb_full_boot <- numeric(n_boot)

  for (i in seq_len(n_boot)) {
    
    aw_boot[i] <- sum(
      runif(nrow(aw_data), aw_data$low, aw_data$high),
      na.rm = TRUE
    )
    
    bb_boot[i] <- sum(
      runif(nrow(bb_data), bb_data$low, bb_data$high),
      na.rm = TRUE
    )
    
    aw_full_boot[i] <- sum(
      runif(nrow(aw_full_data), aw_full_data$low, aw_full_data$high),
      na.rm = TRUE
    )
    
    bb_full_boot[i] <- sum(
      runif(nrow(bb_full_data), bb_full_data$low, bb_full_data$high),
      na.rm = TRUE
    )
  }

  combined_boot <- pmax(aw_boot + bb_boot, 1)

  aw_percent_boot <- 100 * aw_boot / combined_boot
  bb_percent_boot <- 100 * bb_boot / combined_boot

  aw_catch_boot <- (season_catch_kg * aw_percent_boot / 100) / 0.24
  bb_catch_boot <- (season_catch_kg * bb_percent_boot / 100) / 0.24

  aw_exploitation_boot <- aw_catch_boot /
    pmax(aw_full_boot + aw_catch_boot, 1)
  
  bb_exploitation_boot <- bb_catch_boot /
    pmax(bb_full_boot + bb_catch_boot, 1)

  tibble(
    Alewife_percent_low = quantile(aw_percent_boot, 0.025, na.rm = TRUE),
    Alewife_percent_high = quantile(aw_percent_boot, 0.975, na.rm = TRUE),
    Blueback_percent_low = quantile(bb_percent_boot, 0.025, na.rm = TRUE),
    Blueback_percent_high = quantile(bb_percent_boot, 0.975, na.rm = TRUE),
    Alewife_catch_low = quantile(aw_catch_boot, 0.025, na.rm = TRUE),
    Alewife_catch_high = quantile(aw_catch_boot, 0.975, na.rm = TRUE),
    Blueback_catch_low = quantile(bb_catch_boot, 0.025, na.rm = TRUE),
    Blueback_catch_high = quantile(bb_catch_boot, 0.975, na.rm = TRUE),
    Alewife_exploitation_low = quantile(aw_exploitation_boot, 0.025, na.rm = TRUE),
    Alewife_exploitation_high = quantile(aw_exploitation_boot, 0.975, na.rm = TRUE),
    Blueback_exploitation_low = quantile(bb_exploitation_boot, 0.025, na.rm = TRUE),
    Blueback_exploitation_high = quantile(bb_exploitation_boot, 0.975, na.rm = TRUE)
  )
}

for (lag in lag_days_boot) {
  for (year in count_years) {
    year_suffix <- substr(as.character(year), 3, 4)
    aw_name <- paste0("awcount", year_suffix)
    bb_name <- paste0("bbcount", year_suffix)

    if (!exists(aw_name) || !exists(bb_name)) {
      next
    }

    aw_count <- get(aw_name) %>% mutate(Date = count_date(., year))
    bb_count <- get(bb_name) %>% mutate(Date = count_date(., year))
    aw_full <- sum(as.numeric(aw_count$total), na.rm = TRUE)
    
    bb_full <- sum(as.numeric(bb_count$total), na.rm = TRUE)

    season_start <- make_date(year, 3, 15) + lag
    season_end <- make_date(year, 5, 26) + lag

    aw_season <- aw_count %>%
      filter(Date >= season_start & Date < season_end) %>%
      summarise(Total = sum(total, na.rm = TRUE)) %>% pull(Total)

    bb_season <- bb_count %>%
      filter(Date >= season_start & Date < season_end) %>%
      summarise(Total = sum(total, na.rm = TRUE)) %>% pull(Total)

    combined_season <- aw_season + bb_season
    if (combined_season <= 0) {
      next
    }

    season_catch_kg <- catch_with_date %>%
      filter(YEAR == year, Date >= season_start, Date <= season_end) %>%
      summarise(Total_kg = sum(Weight_kg, na.rm = TRUE)) %>%
      pull(Total_kg)

    ci <- bootstrap_lag_summary(
      aw_count = aw_count,
      bb_count = bb_count,
      season_start = season_start,
      season_end = season_end,
      season_catch_kg = season_catch_kg,
      n_boot = 5000
    )

    aw_percent <- 100 * aw_season / combined_season
    bb_percent <- 100 * bb_season / combined_season

    blueback_boot_results <- bind_rows(
      blueback_boot_results,
      tibble(
        Lag = lag,
        Lag_label = paste0(lag, " day"),
        YEAR = year,
        Alewife_count = aw_season,
        Alewife_full_count = aw_full,
        Alewife_catch_fish = (season_catch_kg * aw_percent / 100) / 0.24,
        Alewife_percent = aw_percent,
        Alewife_percent_low = ci$Alewife_percent_low,
        Alewife_percent_high = ci$Alewife_percent_high,
        Alewife_catch_low = ci$Alewife_catch_low,
        Alewife_catch_high = ci$Alewife_catch_high,
        Alewife_exploitation_low = ci$Alewife_exploitation_low,
        Alewife_exploitation_high = ci$Alewife_exploitation_high,
        Blueback_count = bb_season,
        Blueback_full_count = bb_full,
        Blueback_catch_fish = (season_catch_kg * bb_percent / 100) / 0.24,
        Blueback_percent = bb_percent,
        Blueback_percent_low = ci$Blueback_percent_low,
        Blueback_percent_high = ci$Blueback_percent_high,
        Blueback_catch_low = ci$Blueback_catch_low,
        Blueback_catch_high = ci$Blueback_catch_high,
        Blueback_exploitation_low = ci$Blueback_exploitation_low,
        Blueback_exploitation_high = ci$Blueback_exploitation_high
      )
    )
  }
}

blueback_boot_results <- blueback_boot_results %>%
  mutate(
    Alewife_exploitation_rate =
      Alewife_catch_fish /
      pmax(Alewife_full_count + Alewife_catch_fish, 1),
    
    Blueback_exploitation_rate =
      Blueback_catch_fish /
      pmax(Blueback_full_count + Blueback_catch_fish, 1)
  )
print(blueback_boot_results)

plot_dir <- path.expand("~/git/ALOSA.functions/TUS CSAS 2027/plots")
dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)

blueback_catch_boot_plot <- ggplot(blueback_boot_results,
  aes(YEAR, Blueback_catch_fish, colour = Lag_label, fill = Lag_label, group = Lag_label)) +
  geom_ribbon(aes(ymin = Blueback_catch_low, ymax = Blueback_catch_high), alpha = 0.32, colour = NA) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.8) +
  scale_x_continuous(breaks = 2014:2025) +
  scale_y_continuous(labels = scales::comma) +
  labs(x = "Year", y = "Estimated Blueback Herring catch (fish)", colour = "Migration Delay Lag", fill = NULL) +
  guides(fill = "none") +
  theme_classic(base_size = 12) +
  theme(legend.position = "right", axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(plot_dir, "Tusket_blueback_catch_lag_estimates_bootstrapped.png"),
       blueback_catch_boot_plot, width = 9, height = 6, dpi = 300)

blueback_exploitation_boot_plot <- ggplot(blueback_boot_results,
  aes(YEAR, Blueback_exploitation_rate, colour = Lag_label, fill = Lag_label, group = Lag_label)) +
  geom_ribbon(aes(ymin = Blueback_exploitation_low, ymax = Blueback_exploitation_high), alpha = 0.32, colour = NA) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.8) +
  scale_x_continuous(breaks = 2014:2025) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(x = "Year", y = bquote("Blueback Herring exploitation rate"~(mu)), colour = "Migration Delay Lag", fill = NULL) +
  guides(fill = "none") +
  theme_classic(base_size = 12) +
  theme(legend.position = "right", axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(plot_dir, "Tusket_blueback_exploitation_lag_estimates_bootstrapped.png"),
       blueback_exploitation_boot_plot, width = 9, height = 6, dpi = 300)

alewife_catch_boot_plot <- ggplot(blueback_boot_results,
  aes(YEAR, Alewife_catch_fish, colour = Lag_label, fill = Lag_label, group = Lag_label)) +
  geom_ribbon(aes(ymin = Alewife_catch_low, ymax = Alewife_catch_high), alpha = 0.32, colour = NA) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.8) +
  scale_x_continuous(breaks = 2014:2025) +
  scale_y_continuous(labels = scales::comma) +
  labs(x = "Year", y = "Estimated Alewife catch (fish)", colour = "Migration Delay Lag", fill = NULL) +
  guides(fill = "none") +
  theme_classic(base_size = 12) +
  theme(legend.position = "right", axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(plot_dir, "Tusket_alewife_catch_lag_estimates_bootstrapped.png"),
       alewife_catch_boot_plot, width = 9, height = 6, dpi = 300)

alewife_exploitation_boot_plot <- ggplot(blueback_boot_results,
  aes(YEAR, Alewife_exploitation_rate, colour = Lag_label, fill = Lag_label, group = Lag_label)) +
  geom_ribbon(aes(ymin = Alewife_exploitation_low, ymax = Alewife_exploitation_high), alpha = 0.32, colour = NA) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.8) +
  scale_x_continuous(breaks = 2014:2025) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(x = "Year", y = bquote("Alewife exploitation rate"~(mu)), colour = "Migration Delay Lag", fill = NULL) +
  guides(fill = "none") +
  theme_classic(base_size = 12) +
  theme(legend.position = "right", axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(plot_dir, "Tusket_alewife_exploitation_lag_estimates_bootstrapped.png"),
       alewife_exploitation_boot_plot, width = 9, height = 6, dpi = 300)

saveRDS(
  blueback_boot_results,
  "blueback_boot_results.rds"
)
source("Lagged Escapement Comparisons.Rmd")
