# 03 - How spread out are today's institutes?
if (!exists("registry_new")) source("R/01_import_data.R")

current_bands <- filter(bands, school_year == format_year(year_new))

institute_profile <- current_bands |>
  left_join(profile_institutes(current_bands$institute_code, registry_new, municipalities),
            by = "institute_code")

profile_averages <- institute_profile |>
  summarise(
    school_year           = first(school_year),
    institutes            = n(),
    mean_sites            = mean(n_sites[n_sites > 0], na.rm = TRUE),
    mean_municipalities   = mean(n_municipalities[n_municipalities > 0], na.rm = TRUE),
    unmatched_institutes  = sum(is.na(n_sites)),
    unknown_population    = sum(is.na(min_population)),
    unknown_mountain      = sum(is.na(has_mountain_site))
  )

# Largest municipality served by institutes with at least one small municipality
with_small <- filter(institute_profile, min_population <= small_municipality)
max_population_classes <- with_small |>
  count(class = cut(
    max_population, c(-Inf, 5000, 10000, 20000, 50000, 100000, Inf),
    labels = c("Up to 5,000", "5,001-10,000", "10,001-20,000",
               "20,001-50,000", "50,001-100,000", "Over 100,000")
  ), .drop = FALSE) |>
  add_percent()

profile_distributions <- bind_rows(
  count_classes(institute_profile$n_sites, 6) |>
    mutate(group = "All institutes", variable = "Number of sites"),
  count_classes(institute_profile$n_municipalities, 5) |>
    mutate(group = "All institutes", variable = "Number of municipalities"),
  count_classes(filter(institute_profile, has_mountain_site)$n_municipalities, 5) |>
    mutate(group = "With a mountain site", variable = "Number of municipalities"),
  count_classes(filter(with_small, institution_type == "Comprehensive institute")$n_municipalities, 5) |>
    mutate(group = "Comprehensive, with a small municipality", variable = "Number of municipalities"),
  max_population_classes |>
    mutate(group = "With a small municipality", variable = "Population of largest municipality")
) |>
  select(group, variable, class, n, percent)

print(profile_averages, width = Inf)
print(profile_distributions, n = Inf)
write_csv(institute_profile, file.path(output_dir, "institute_profile.csv"), na = "")
write_csv(profile_averages, file.path(output_dir, "profile_averages.csv"))
write_csv(profile_distributions, file.path(output_dir, "profile_distributions.csv"))
