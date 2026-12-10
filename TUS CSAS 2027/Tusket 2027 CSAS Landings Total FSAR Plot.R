library(dplyr)

if (!exists("catch")) {
  stop("The catch object was not found. Load or pull the MARFIS catch data first.")
}

years <- 1993:2026

combined_landings <- read.csv(
  "~/git/ALOSA.functions/TUS CSAS 2027/Tusket_Annis_Landings_Combined_Bowlby.csv",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

names(combined_landings)[names(combined_landings) == "River"] <- "RIVER"
names(combined_landings)[names(combined_landings) == "Year"] <- "YEAR"
names(combined_landings)[names(combined_landings) == "Total Landings (kg)"] <- "CSV_Landings_kg"

river_info <- list(
  list(
    river = "TUSKET",
    river_csv = "Tusket",
    title = "Tusket River"
  ),
  list(
    river = "ANNIS",
    river_csv = "Annis",
    title = "Annis River"
  )
)

plot_dir <- path.expand("~/git/ALOSA.functions/TUS CSAS 2027/plots")
#dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)

for (r in river_info) {
  
  catch_by_year <- catch %>%
    filter(
      RIVERNAME_CLEANED == r$river,
      YEAR %in% 2015:2026,
      !is.na(FV_WEIGHT),
      !is.na(MEASUREMENT_UNIT)
    ) %>%
    mutate(
      YEAR = as.integer(YEAR),
      Weight_kg = case_when(
        toupper(MEASUREMENT_UNIT) == "KILOGRAMS" ~ as.numeric(FV_WEIGHT),
        toupper(MEASUREMENT_UNIT) == "POUNDS" ~ as.numeric(FV_WEIGHT) / 2.2046226218,
        TRUE ~ NA_real_
      )
    ) %>%
    filter(!is.na(Weight_kg)) %>%
    group_by(YEAR) %>%
    summarise(
      Landings_kg = sum(Weight_kg, na.rm = TRUE),
      .groups = "drop"
    )
  
  annual_landings <- tibble(YEAR = years) %>%
    left_join(catch_by_year, by = "YEAR") %>%
    left_join(
      combined_landings %>%
        filter(RIVER == r$river_csv) %>%
        select(YEAR, CSV_Landings_kg),
      by = "YEAR"
    ) %>%
    mutate(
      Landings_kg = ifelse(
        YEAR <= 2014 & !is.na(CSV_Landings_kg),
        CSV_Landings_kg,
        ifelse(is.na(Landings_kg), 0, Landings_kg)
      ),
      
      Landings_fish = (Landings_kg / 0.24)/1000
    ) %>%
    select(
      YEAR,
      Landings_kg,
      Landings_fish
    )
  
  print(annual_landings)
  
  plot_specs <- list(
    
    list(
      variable = "Landings_kg",
      ylabel = "Catch (kg)",
      legend = "Catch (kg)",
      suffix = "_annual_landings_kg.png"
    ),
    
    list(
      variable = "Landings_fish",
      ylabel = "Catch (thousands of fish)",
      legend = "Catch (fish)",
      suffix = "_annual_landings_fish.png"
    )
    
  )
  
  for (p in plot_specs) {
    
    png(
      filename = file.path(
        plot_dir,
        paste0(
          gsub(" ", "_", r$title),
          p$suffix
        )
      ),
      width = 8,
      height = 5,
      units = "in",
      res = 300
    )
    
    par(
      mar = c(4, 7, 2, 2),
      cex = 1
    )
    
    yl <- c(
      0,
      max(
        annual_landings[[p$variable]],
        na.rm = TRUE
      ) * 1.15
    )
    
    plot(
      annual_landings$YEAR,
      annual_landings[[p$variable]],
      type = "n",
      axes = FALSE,
      xlab = "",
      ylab = "",
      ylim = yl
    )
    
    lines(
      annual_landings$YEAR,
      annual_landings[[p$variable]],
      lwd = 2
    )
    
    legend(
      "topleft",
      legend = p$legend,
      lty = 1,
      lwd = 2,
      bty = "o",
      box.lwd = 0.5,
      cex = 0.85
    )
    
    axis(
      side = 1,
      at = 1993:2026,
      labels = 1993:2026,
      padj = -0.5
    )
    
    axis(
      side = 2,
      las = 1,
      hadj = 0.9
    )
    
    mtext(
      side = 3,
      text = paste(r$title, "-", p$legend),
      line = 0.5,
      cex = 1.1
    )
    
    mtext(
      side = 1,
      text = "Year",
      line = 2.5,
      cex = 1
    )
    
    mtext(
      side = 2,
      text = p$ylabel,
      line = 4.5,
      cex = 1
    )
    
    box()
    
    dev.off()
  }
}
