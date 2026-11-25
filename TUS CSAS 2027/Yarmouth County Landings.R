##script to summarize landings data for Yarmouth county
source("~/git/ALOSA.functions/functions/sourcery.R")
sourcery()

#bring in previous pull
setwd("R:/Science/Population Ecology Division/DFD/Alosa/MARFISSCI")
load("29OCT2026 MARFIS PULL.Rdata")

#something's messed up with the note columns this will fix it
catch$NOTES<-iconv(catch$NOTES, from = "latin1", to = "UTF-8", sub = "byte")

#to clean the data, run this. it takes awhile.
source("R:/Science/Population Ecology Division/DFD/Alosa/MARFISSCI/MARFIS_error_cleaner.R")

df <- marfis_error_cleaner(
  catch = catch,
  years = "all",
  convert_to_kgs = FALSE,
  tidy_data = FALSE,
  correct_eel_pot = TRUE,
  unknown_rivers_are_na = TRUE,
  unknown_gear_are_na = TRUE
)

df<-df[df$COUNTY=="YARMOUTH COUNTY",]

#at this point we should be ready to check the data or make corrections
#You can use the function present.MARFIS.data to organize it so it matches the logs for easy checking
#eg
catch.sub<-present.MARFIS.data(licence = 120027,year = 2026,catch = catch,write=F)
catch.sub <- select(catch.sub, "LICENCE_ID", "YEAR", "MONTH", "DAY", "FV_DATE_FISHED", "RIVERNAME_LOGBOOK", "RIVERNAME_CLEANED", "COUNTY", "FV_GEAR_CODE","FV_HOURS_FISHED", "MEASUREMENT_UNIT", "FV_WEIGHT")
catch.sub <- catch.sub |> arrange(FV_DATE_FISHED)
catch.sub$numbah <- catch.sub[catch.sub$MEASUREMENT_UNIT == "KILOGRAMS", "FV_WEIGHT"]/.24

#test error clean
catch.sub[!(catch.sub$LICENCE_ID == 120675 & catch.sub$FV_DATE_FISHED %in% c(ymd("2016-04-20"),
                                                                            ymd("2016-03-27"),
                                                                            ymd("2016-05-04"),
                                                                            ymd("2016-04-27"))),]

dnf <- didnotfish |> arrange(LICENCE_ID)
dnf[dnf$YEAR == 2016 & dnf$LICENCE_ID == 337079,]


