# 04 - Long-term trend, complexity bands and institution types
if (!exists("bands")) source("R/01_import_data.R")

# ---- Trend -------------------------------------------------------------------
# Figures entered by hand from the Ministry of Education portal
trend <- tibble(
  year         = c("201516", "201617", "201718", "201819", "201920", "202021",
                   "202122", "202223", "202324", "202425", "202526", "202627"),
  head_offices = c(8508, 8406, 8349, 8288, 8224, 8184, 8159, 8137, 8089, 7600, 7476, 7391),
  school_sites = c(41284, 41158, 41050, 40881, 40756, 40659, 40584, 40467, 40324, 40074, 39496, 39713)
)

# Cross-check: sites counted in the registry files available in data_dir
count_registry_sites <- function(year) {
  file <- registry_file(year, data_dir)
  if (is.na(file)) return(NA_integer_)
  sites <- read_csv(file, col_types = cols(.default = col_character()),
                    col_select = any_of("SEDESCOLASTICA"), progress = FALSE)
  if (ncol(sites) == 0) return(NA_integer_)
  sum(clean_text(sites$SEDESCOLASTICA) %in% "SI")
}

school_trend <- trend |>
  mutate(
    school_year           = format_year(year),
    head_offices_index    = 100 * head_offices / first(head_offices),
    school_sites_index    = 100 * school_sites / first(school_sites),
    registry_school_sites = vapply(year, count_registry_sites, integer(1), USE.NAMES = FALSE)
  ) |>
  select(school_year, head_offices, school_sites, head_offices_index,
         school_sites_index, registry_school_sites)

png(file.path(output_dir, "school_trend.png"), width = 1600, height = 900, res = 160)
matplot(select(school_trend, ends_with("_index")), type = "o", pch = 1:2, lty = 1:2,
        xaxt = "n", xlab = "School year",
        ylab = paste0("Index (", school_trend$school_year[1], " = 100)"))
axis(1, at = seq_len(nrow(school_trend)), labels = school_trend$school_year, cex.axis = 0.7)
abline(h = 100, lty = 3)
legend("bottomleft", c("Head offices", "School sites"), pch = 1:2, lty = 1:2, col = 1:2)
dev.off()

# ---- Complexity bands and institution types ----------------------------------
banded <- filter(bands, complexity_band %in% c("A", "B", "C"))

complexity_bands <- banded |>
  count(school_year, complexity_band) |>
  complete(school_year, complexity_band = c("A", "B", "C"), fill = list(n = 0)) |>
  group_by(school_year) |>
  add_percent() |>
  ungroup()

band_a_by_province <- banded |>
  filter(school_year == format_year(year_new)) |>
  group_by(region, province) |>
  summarise(n_institutes = n(), n_band_a = sum(complexity_band == "A"), .groups = "drop") |>
  mutate(percent_band_a = 100 * n_band_a / n_institutes) |>
  arrange(desc(percent_band_a), region, province)

institution_types <- bands |>
  filter(!is.na(institution_type)) |>
  count(school_year, institution_type) |>
  group_by(school_year) |>
  add_percent() |>
  arrange(school_year, desc(n)) |>
  ungroup()

print(school_trend, width = Inf)
print(complexity_bands, n = Inf)
write_csv(school_trend, file.path(output_dir, "school_trend.csv"), na = "")
write_csv(complexity_bands, file.path(output_dir, "complexity_bands.csv"))
write_csv(band_a_by_province, file.path(output_dir, "band_a_by_province.csv"))
write_csv(institution_types, file.path(output_dir, "institution_types.csv"))
