
#Lines 12-68 of Connecting_Data_GEOID: loads in and combines data initial sets

library(dplyr)
library(readr)
library(ggplot2)
library(survival)
library(survminer)
library(ggfortify)

unos <- readRDS("../data-raw/unos-ltx-art.rds")


us_zips<- read_csv(
  "../data/us-zips.csv",
  col_types = cols(
    .default = col_guess(),
    zip_code = col_character(),
    county_fips = col_character()
  )
)

#Combining the UNOS dataset with the zip code data set from GitHub

unos <- unos %>%
  mutate(ZIP = sprintf("%05d", as.integer(PERM_ZIP_TRR)))

merged_data <- unos %>%
  left_join(
    us_zips,
    by = c("PERM_ZIP_TRR" = "zip_code")
  )

#Making sure the merged data carried the same number of rows so we didn't lose any data

nrow(unos)
nrow(merged_data)


# Check how many observations successfully matched to a county FIPS code
sum(!is.na(merged_data$county_fips))

# Check how many observations are missing a county FIPS code after merging
sum(is.na(merged_data$county_fips))

