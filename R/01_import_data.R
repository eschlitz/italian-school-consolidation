# 01 - Settings and data import
# Run from the repository root. The other scripts load this one when needed.

# ---- Settings to change ------------------------------------------------------
data_dir   <- "data/raw"
output_dir <- "output"

year_old   <- "201617"                                    # start of the comparison
year_new   <- "202627"                                    # end of the comparison
band_years <- c("202324", "202425", "202526", "202627")   # must include year_new

small_municipality <- 5000                                # residents

# Manual correction: Castegnero Nanto, created by merging two municipalities
merged_codes      <- c("C056", "F838")                    # cadastral codes
merged_istat      <- "024129"
merged_population <- 5853

# ---- Import ------------------------------------------------------------------
source("R/functions.R")
stopifnot(year_new %in% band_years)
dir.create(output_dir, showWarnings = FALSE)

registry_old <- read_registry(year_old, data_dir)
registry_new <- read_registry(year_new, data_dir)
bands        <- bind_rows(lapply(band_years, read_bands, dir = data_dir))

municipalities <- build_municipalities(
  registry_new$CODICECOMUNESCUOLA, data_dir,
  merged_codes, merged_istat, merged_population
)

message("Municipalities without population: ", sum(is.na(municipalities$population)),
        " | without mountain status: ", sum(is.na(municipalities$mountain)))
