library(dplyr)
library(tidyr)
library(lubridate)

source("~/git/ALOSA.functions/TUS CSAS 2027/tus27 data setup.R")

missing_replacements <- list(
  Alewife = list(
    "2015" = function(missing) missing - c(1, -2, -1),
    "2019" = function(missing) missing - c(1, -1, 1, -1, 1, 1, 1, 1, -1),
    "2021" = function(missing) missing - c(1, -1, 1, -1, 1, -1, 1, -1),
    "2022" = function(missing) missing - 1
  ),
  Blueback = list(
    "2015" = function(missing) missing - c(1, -2, -1),
    "2019" = function(missing) missing - c(1, -1, 1, -1, 1, 1, 1, 1, -1)
  )
)

method_lookup <- list(
  Alewife = c("2014" = "daily", "2015" = "daily", "2019" = "daily",
              "2021" = "daily", "2022" = "daily", "2024" = "weekly", "2025" = "weekly"),
  Blueback = c("2014" = "daily", "2015" = "daily", "2019" = "daily",
              "2021" = "daily", "2022" = "daily", "2024" = "weekly", "2025" = "weekly")
)

missing_table <- tibble()

for (species in c("Alewife", "Blueback")) {
  spp_id <- if (species == "Alewife") 3501 else 3502
  species_rules <- missing_replacements[[species]]

  for (year_chr in names(species_rules)) {
    year <- as.integer(year_chr)

    bio <- get.bio.data(
      year = year,
      siteID = 2,
      sppID = spp_id,
      channel = channel
    )

    bio <- bio %>%
      mutate(
        date = make_date(YEAR, MON, DAY),
        dayofyear = yday(date)
      )

    missing_doy <- suppressMessages(missing.days(bio))

    if (length(missing_doy) == 0) {
      next
    }

    replacement_doy <- species_rules[[year_chr]](missing_doy)

    missing_table <- bind_rows(
      missing_table,
      tibble(
        Species = species,
        Year = year,
        Missing_from = "biodata",
        Weighting_method = method_lookup[[species]][year_chr],
        Missing_date = make_date(year, 1, 1) + missing_doy - 1,
        Replacement_date = make_date(year, 1, 1) + replacement_doy - 1
      )
    )
  }
}

count_bio_pairs <- list(
  Alewife = list(
    "2014" = c(count = "awcount14"),
    "2015" = c(count = "awcount15"),
    "2019" = c(count = "awcount19"),
    "2021" = c(count = "awcount21"),
    "2022" = c(count = "awcount22"),
    "2024" = c(count = "awcount24"),
    "2025" = c(count = "awcount25")
  ),
  Blueback = list(
    "2014" = c(count = "bbcount14"),
    "2015" = c(count = "bbcount15"),
    "2019" = c(count = "bbcount19"),
    "2021" = c(count = "bbcount21"),
    "2022" = c(count = "bbcount22"),
    "2024" = c(count = "bbcount24"),
    "2025" = c(count = "bbcount25")
  )
)

for (species in names(count_bio_pairs)) {
  combined_bio <- if (species == "Alewife") awbiodata else bbbiodata

  combined_bio_dates <- combined_bio %>%
    transmute(
      Year = as.integer(YEAR),
      date = make_date(YEAR, MON, DAY)
    ) %>%
    distinct()

  for (year_chr in names(count_bio_pairs[[species]])) {
    pair <- count_bio_pairs[[species]][[year_chr]]
    count <- get(pair[["count"]])

    count_dates <- if ("date" %in% names(count) && !all(is.na(count$date))) {
      tibble(date = as.Date(count$date))
    } else {
      tibble(
        date = make_date(
          year = if ("year" %in% names(count)) as.integer(count$year) else as.integer(year_chr),
          month = count$mon,
          day = count$day
        )
      )
    } %>%
      filter(!is.na(date)) %>%
      distinct()

    bio_dates <- combined_bio_dates %>%
      filter(Year == as.integer(year_chr)) %>%
      select(date)

    missing_count_dates <- count_dates %>%
      anti_join(bio_dates, by = "date")

    if (nrow(missing_count_dates) > 0) {
      missing_table <- bind_rows(
        missing_table,
        missing_count_dates %>%
          transmute(
            Species = species,
            Year = as.integer(year_chr),
            Missing_from = "counts",
            Weighting_method = method_lookup[[species]][year_chr],
            Missing_date = date,
            Replacement_date = as.Date(NA)
          )
      )
    }
  }
}

for (species in names(count_bio_pairs)) {
  for (year_chr in names(count_bio_pairs[[species]])) {
    pair <- count_bio_pairs[[species]][[year_chr]]
    count <- get(pair[["count"]])

    count_dates <- count %>%
      transmute(date = make_date(year, mon, day)) %>%
      distinct()

    if (nrow(count_dates) == 0) {
      next
    }

    all_count_dates <- tibble(
      date = seq(
        min(count_dates$date, na.rm = TRUE),
        max(count_dates$date, na.rm = TRUE),
        by = "day"
      )
    )

    missing_count_dates <- all_count_dates %>%
      anti_join(count_dates, by = "date")

    if (nrow(missing_count_dates) > 0) {
      replacements_for_year <- missing_table %>%
        filter(
          Species == species,
          Year == as.integer(year_chr),
          Missing_from == "biodata"
        ) %>%
        select(Missing_date, Replacement_date)

      missing_count_dates <- missing_count_dates %>%
        left_join(replacements_for_year,
                  by = c("date" = "Missing_date"))

      missing_table <- bind_rows(
        missing_table,
        missing_count_dates %>%
          transmute(
            Species = species,
            Year = as.integer(year_chr),
            Missing_from = "counts",
            Weighting_method = method_lookup[[species]][year_chr],
            Missing_date = date,
            Replacement_date = Replacement_date
          )
      )
    }
  }
}

# Find bio sampling dates that have no count data recorded for that date
# Dates with biodata but no count record: use date presence only.
# Rows with total == 0 still count as present and are never included.
bio_dates_without_counts <- tibble()

for (species in names(count_bio_pairs)) {
  combined_bio_dates <- if (species == "Alewife") awbiodata else bbbiodata
  combined_bio_dates <- combined_bio_dates %>%
    transmute(
      Year = as.integer(YEAR),
      Missing_date = make_date(YEAR, MON, DAY)
    ) %>%
    filter(!is.na(Missing_date)) %>%
    distinct()

  for (year_chr in names(count_bio_pairs[[species]])) {
    pair <- count_bio_pairs[[species]][[year_chr]]
    count <- get(pair[["count"]])

    present_count_dates <- if ("date" %in% names(count) && !all(is.na(count$date))) {
      tibble(Missing_date = as.Date(count$date))
    } else {
      tibble(
        Missing_date = make_date(
          year = if ("year" %in% names(count)) as.integer(count$year) else as.integer(year_chr),
          month = count$mon,
          day = count$day
        )
      )
    } %>%
      filter(!is.na(Missing_date)) %>%
      distinct()

    unmatched_bio_dates <- combined_bio_dates %>%
      filter(Year == as.integer(year_chr)) %>%
      anti_join(present_count_dates, by = "Missing_date") %>%
      transmute(
        Species = species,
        Year,
        Missing_from = "bio_without_counts",
        Weighting_method = method_lookup[[species]][year_chr],
        Missing_date,
        Replacement_date = as.Date(NA)
      )

    bio_dates_without_counts <- bind_rows(
      bio_dates_without_counts,
      unmatched_bio_dates
    )
  }
}

missing_table <- bind_rows(missing_table, bio_dates_without_counts)

missing_table <- missing_table %>%
  distinct(Species, Year, Missing_from, Missing_date, Replacement_date,
           Weighting_method) %>%
  arrange(Species, Year, Missing_date, Missing_from)

print(missing_table)

biodata_coverage_table <- missing_table %>%
  filter(Missing_from %in% c("biodata", "bio_without_counts")) %>%
  distinct(Missing_date, Replacement_date, Missing_from) %>%
  arrange(Missing_from, Missing_date)

print("Biodata coverage issues:")
print(biodata_coverage_table)

project_dir <- "C:/Users/naug/Documents/git/ALOSA.functions/TUS CSAS 2027"
if (!dir.exists(project_dir)) {
  stop("Output directory does not exist: ", project_dir)
}

output_dir <- project_dir

write.csv(
  biodata_coverage_table,
  file = file.path(output_dir, "Tusket_biodata_coverage.csv"),
  row.names = FALSE,
  na = ""
)

#==============================================
# Combined species: dates where fewer fish were counted than sampled
#==============================================
fewer_counted_than_sampled <- tibble()

for (year_chr in names(count_bio_pairs[["Alewife"]])) {
  year <- as.integer(year_chr)

  count_by_date <- tibble()
  for (species in names(count_bio_pairs)) {
    pair <- count_bio_pairs[[species]][[year_chr]]
    count <- get(pair[["count"]])

    count_by_date <- bind_rows(
      count_by_date,
      count %>%
        mutate(Date = make_date(year, mon, day)) %>%
        filter(!is.na(Date), !is.na(total)) %>%
        transmute(Date, total)
    )
  }

  count_by_date <- count_by_date %>%
    group_by(Date) %>%
    summarise(Estimated_counted = sum(total, na.rm = TRUE), .groups = "drop")

  sampled_by_date <- tibble()
  for (species in names(count_bio_pairs)) {
    combined_bio <- if (species == "Alewife") awbiodata else bbbiodata

    sampled_by_date <- bind_rows(
      sampled_by_date,
      combined_bio %>%
        filter(as.integer(YEAR) == year) %>%
        mutate(Date = make_date(YEAR, MON, DAY)) %>%
        filter(!is.na(Date), !is.na(FORK_LENGTH)) %>%
        transmute(Date)
    )
  }

  sampled_by_date <- sampled_by_date %>%
    count(Date, name = "Number_sampled")

  comparison <- full_join(
    sampled_by_date,
    count_by_date,
    by = "Date"
  ) %>%
    mutate(
      Year = year,
      Number_sampled = replace_na(Number_sampled, 0)
    ) %>%
    filter(Number_sampled > Estimated_counted | is.na(Estimated_counted)) %>%
    transmute(
      Year,
      Date,
      Number_sampled,
      Estimated_counted,
      Difference = if_else(
        is.na(Estimated_counted),
        as.numeric(NA),
        Number_sampled - Estimated_counted
      )
    )

  fewer_counted_than_sampled <- bind_rows(
    fewer_counted_than_sampled,
    comparison
  )
}

fewer_counted_than_sampled <- fewer_counted_than_sampled %>%
  arrange(Year, Date)

cat("Number of dates where fewer fish were counted than sampled:",
    nrow(fewer_counted_than_sampled), "\n")
print(fewer_counted_than_sampled)

write.csv(
  fewer_counted_than_sampled,
  file = file.path(output_dir, "Tusket_fewer_counted_than_sampled.csv"),
  row.names = FALSE
)

# Directly identify gaps in the combined Alewife and Blueback count files.
# A date is missing only if it is absent from both species count files for that year.
count_missing_table <- tibble()

for (year_chr in names(count_bio_pairs[["Alewife"]])) {
  year <- as.integer(year_chr)

  count_dates <- bind_rows(
    get(count_bio_pairs[["Alewife"]][[year_chr]][["count"]]) %>%
      transmute(date = make_date(year, mon, day)),
    get(count_bio_pairs[["Blueback"]][[year_chr]][["count"]]) %>%
      transmute(date = make_date(year, mon, day))
  ) %>%
    filter(!is.na(date)) %>%
    distinct()

  if (nrow(count_dates) == 0) next

  all_count_dates <- tibble(
    date = seq(min(count_dates$date), max(count_dates$date), by = "day")
  )

  count_missing_table <- bind_rows(
    count_missing_table,
    all_count_dates %>%
      anti_join(count_dates, by = "date") %>%
      transmute(
        Species = "Combined",
        Year = year,
        Missing_from = "counts",
        Weighting_method = NA_character_,
        Missing_date = date,
        Replacement_date = as.Date(NA)
      )
  )
}

missing_table <- bind_rows(missing_table, count_missing_table)

missing_table <- missing_table %>%
  distinct(Species, Year, Missing_from, Missing_date, Replacement_date,
           Weighting_method) %>%
  arrange(Species, Year, Missing_date, Missing_from)

print(missing_table)

biodata_coverage_table <- missing_table %>%
  filter(Missing_from %in% c("biodata", "bio_without_counts")) %>%
  distinct(Missing_date, Replacement_date, Missing_from) %>%
  arrange(Missing_from, Missing_date)

print("Biodata coverage issues:")
print(biodata_coverage_table)

output_dir <- "C:/Users/naug/Documents/git/ALOSA.functions/TUS CSAS 2027"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

if (!dir.exists(output_dir)) {
  stop("Cannot access output directory: ", output_dir)
}

count_output_file <- file.path(output_dir, "Tusket_missing_count_days.csv")

write.csv(
  count_coverage_table,
  file = count_output_file,
  row.names = FALSE,
  na = ""
)

cat("Missing count table saved to:", count_output_file, "\n")

all_present_count_dates <- tibble()

for (species in names(count_bio_pairs)) {
  for (year_chr in names(count_bio_pairs[[species]])) {
    pair <- count_bio_pairs[[species]][[year_chr]]
    count <- get(pair[["count"]])

    count_dates_for_year <- if ("date" %in% names(count) && !all(is.na(count$date))) {
      tibble(Missing_date = as.Date(count$date))
    } else {
      tibble(
        Missing_date = make_date(
          year = if ("year" %in% names(count)) as.integer(count$year) else as.integer(year_chr),
          month = count$mon,
          day = count$day
        )
      )
    } %>%
      filter(!is.na(Missing_date)) %>%
      distinct()

    all_present_count_dates <- bind_rows(
      all_present_count_dates,
      count_dates_for_year
    )
  }
}

biodata_coverage_table <- biodata_coverage_table %>%
  anti_join(
    all_present_count_dates,
    by = "Missing_date"
  )

present_count_dates <- tibble()

for (species in names(count_bio_pairs)) {
  for (year_chr in names(count_bio_pairs[[species]])) {
    pair <- count_bio_pairs[[species]][[year_chr]]
    count <- get(pair[["count"]])

    species_dates <- if ("date" %in% names(count) && !all(is.na(count$date))) {
      tibble(Missing_date = as.Date(count$date))
    } else {
      tibble(
        Missing_date = make_date(
          year = if ("year" %in% names(count)) as.integer(count$year) else as.integer(year_chr),
          month = count$mon,
          day = count$day
        )
      )
    } %>%
      filter(!is.na(Missing_date)) %>%
      distinct()

    present_count_dates <- bind_rows(present_count_dates, species_dates)
  }
}

present_count_dates <- present_count_dates %>% distinct(Missing_date)

biodata_coverage_table <- biodata_coverage_table %>%
  filter(
    Missing_from != "bio_without_counts" |
      !Missing_date %in% present_count_dates$Missing_date
  )
