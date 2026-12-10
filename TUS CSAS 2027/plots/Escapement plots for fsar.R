library(dplyr)
library(lubridate)

# Run this setup first if the awcount and bbcount objects are not already in the environment:
# source("~/git/ALOSA.functions/TUS CSAS 2027/tus27 data setup.R")

count_years <- 2014:2025

annual_fish_count <- tibble()

for (year in count_years) {
  year_suffix <- substr(as.character(year), 3, 4)
  aw_name <- paste0("awcount", year_suffix)

  if (!exists(aw_name)) {
    warning("Skipping ", year, ": missing ", aw_name)
    next
  }

  aw_count <- get(aw_name)

  estimate <- sum(aw_count$total, na.rm = TRUE)
  lower <- sum(aw_count$clow, na.rm = TRUE)
  upper <- sum(aw_count$chigh, na.rm = TRUE)

  annual_fish_count <- bind_rows(
    annual_fish_count,
    tibble(
      Year = year,
      Total = estimate,
      Low = pmax(0, pmin(lower, estimate)),
      High = pmax(estimate, upper)
    )
  )
}

annual_fish_count <- annual_fish_count %>%
  arrange(Year) %>%
  mutate(Segment = cumsum(c(1, diff(Year) != 1)))

annual_fish_count_2019 <- annual_fish_count %>%
  filter(Year == 2019)

annual_fish_count <- annual_fish_count %>%
  filter(Year != 2019)

annual_fish_count <- annual_fish_count %>%
  arrange(Year) %>%
  mutate(Segment = cumsum(c(1, diff(Year) != 1)))

#change to thousands of fish
annual_fish_count <- annual_fish_count %>%
  mutate(
    Total_k = Total / 1000,
    Low_k   = Low / 1000,
    High_k  = High / 1000
  )

annual_fish_count_2019 <- annual_fish_count_2019 %>%
  mutate(
    Total_k = Total / 1000,
    Low_k   = Low / 1000,
    High_k  = High / 1000
  )

USR_k <- 3098547 / 1000
LRP_k <- 2086068 / 1000

print(annual_fish_count)

plot_dir <- path.expand("~/git/ALOSA.functions/TUS CSAS 2027/plots")
dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)

png(
  filename = file.path(plot_dir, "Annual_alewife_number_escapement.png"),
  width = 8,
  height = 5,
  units = "in",
  res = 300
)

par(mar = c(4, 7, 2, 2), cex = 1)

yl <- c(0, max(c(annual_fish_count$High_k,
                 annual_fish_count_2019$High_k,
                 USR_k), na.rm = TRUE) * 1.25)

plot(
  Total ~ Year,
  data = annual_fish_count,
  type = "n",
  axes = FALSE,
  xlab = "",
  ylab = "",
  ylim = yl
)

for (segment_id in unique(annual_fish_count$Segment)) {
  segment_data <- annual_fish_count %>%
    filter(Segment == segment_id)

  polygon(
    x = c(segment_data$Year, rev(segment_data$Year)),
    y = c(segment_data$Low_k, rev(segment_data$High_k)),
    col = grey(0.82),
    border = NA
  )

  lines(
    Total_k ~ Year,
    data = segment_data,
    type = "l",
    lwd = 2
  )
}

abline(h = USR_k, lty = 2, lwd = 2, col = "green3")
abline(h = LRP_k, lty = 2, lwd = 2, col = "red")

legend(
  "topleft",
  legend = c("Alewife count", "95% confidence interval", "USR", "LRP"),
  lty = c(1, -1, 2, 2),
  lwd = c(2, 0, 2, 2),
  pch = c(NA, 15, NA, NA),
  col = c("black", grey(0.82), "green3", "red"),
  bty = "o",
  box.lwd = 0.5,
  cex = 0.75
)

axis(side = 1,
     at = 2014:2025,
     labels = 2014:2025,
     padj = -0.5)
axis(side = 2, las = 1, hadj = 0.9)
mtext(side = 1, "Year", line = 2.5, cex = 1)
mtext(side = 2, "Thousands of Fish", line = 4.5, cex = 1)
box()

if (nrow(annual_fish_count_2019) > 0) {
  arrows(
    x0 = annual_fish_count_2019$Year,
    y0 = annual_fish_count_2019$Low_k,
    x1 = annual_fish_count_2019$Year,
    y1 = annual_fish_count_2019$High_k,
    length = 0.08,
    angle = 90,
    code = 3,
    col = grey(0.72),
    lwd = 2
  )

  points(
    annual_fish_count_2019$Year,
    annual_fish_count_2019$Total_k,
    pch = 16,
    cex = 0.9,
    col = "black"
  )
}

dev.off()

#============================================================
# Blueback Herring annual counts
#============================================================
annual_bb_count <- tibble()

for (year in count_years) {
  year_suffix <- substr(as.character(year), 3, 4)
  bb_name <- paste0("bbcount", year_suffix)

  if (!exists(bb_name)) {
    warning("Skipping ", year, ": missing ", bb_name)
    next
  }

  bb_count <- get(bb_name)

  estimate <- sum(bb_count$total, na.rm = TRUE)
  lower <- sum(bb_count$clow, na.rm = TRUE)
  upper <- sum(bb_count$chigh, na.rm = TRUE)

  annual_bb_count <- bind_rows(
    annual_bb_count,
    tibble(
      Year = year,
      Total = estimate,
      Low = pmax(0, pmin(lower, estimate)),
      High = pmax(estimate, upper)
    )
  )
}

annual_bb_count <- annual_bb_count %>%
  arrange(Year)

annual_bb_count_2019 <- annual_bb_count %>%
  filter(Year == 2019)

annual_bb_count <- annual_bb_count %>%
  filter(Year != 2019) %>%
  mutate(Segment = cumsum(c(1, diff(Year) != 1)))

annual_bb_count <- annual_bb_count %>%
  mutate(
    Total_k = Total / 1000,
    Low_k   = Low / 1000,
    High_k  = High / 1000
  )

annual_bb_count_2019 <- annual_bb_count_2019 %>%
  mutate(
    Total_k = Total / 1000,
    Low_k   = Low / 1000,
    High_k  = High / 1000
  )

print(annual_bb_count)

png(
  filename = file.path(plot_dir, "Annual_blueback_number_escapement.png"),
  width = 8,
  height = 5,
  units = "in",
  res = 300
)

par(mar = c(4, 7, 2, 2), cex = 1)

yl <- c(0, max(c(annual_bb_count$High_k,
                 annual_bb_count_2019$High_k), na.rm = TRUE) * 1.25)

plot(
  Total_k ~ Year,
  data = annual_bb_count,
  type = "n",
  axes = FALSE,
  xlab = "",
  ylab = "",
  ylim = yl
)

for (segment_id in unique(annual_bb_count$Segment)) {
  segment_data <- annual_bb_count %>%
    filter(Segment == segment_id)

  polygon(
    x = c(segment_data$Year, rev(segment_data$Year)),
    y = c(segment_data$Low_k, rev(segment_data$High_k)),
    col = grey(0.82),
    border = NA
  )

  lines(
    Total_k ~ Year,
    data = segment_data,
    type = "l",
    lwd = 2
  )
}

legend(
  "topleft",
  legend = c("Blueback Herring count", "95% confidence interval"),
  lty = c(1, -1),
  lwd = c(2, 0),
  pch = c(NA, 15),
  col = c("black", grey(0.82)),
  bty = "o",
  box.lwd = 0.5,
  cex = 0.75
)

axis(side = 1,
     at = 2014:2025,
     labels = 2014:2025,
     padj = -0.5)
axis(side = 2, las = 1, hadj = 0.9)
mtext(side = 1, "Year", line = 2.5, cex = 1)
mtext(side = 2, "Thousands of Fish", line = 4.5, cex = 1)
box()

if (nrow(annual_bb_count_2019) > 0) {
  arrows(
    x0 = annual_bb_count_2019$Year,
    y0 = annual_bb_count_2019$Low_k,
    x1 = annual_bb_count_2019$Year,
    y1 = annual_bb_count_2019$High_k,
    length = 0.08,
    angle = 90,
    code = 3,
    col = grey(0.72),
    lwd = 2
  )

  points(
    annual_bb_count_2019$Year,
    annual_bb_count_2019$Total_k,
    pch = 16,
    cex = 0.9,
    col = "black"
  )
}

dev.off()
