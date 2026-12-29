# 02 - How much of the fall in institutes comes from closures, and how much from mergers?
if (!exists("registry_old")) source("R/01_import_data.R")

assigned_old <- assign_head_institute(registry_old)
assigned_new <- assign_head_institute(registry_new)

# Result of the cleaning step: check the size of the "unassigned" group
cleaning_summary <- bind_rows(
  mutate(assigned_old, school_year = format_year(year_old)),
  mutate(assigned_new, school_year = format_year(year_new))
) |>
  group_by(school_year, status) |>
  summarise(n_rows = n(), n_reference_codes = n_distinct(CODICEISTITUTORIFERIMENTO),
            .groups = "drop")

closures_vs_mergers <- decompose_change(active_sites(assigned_old), active_sites(assigned_new)) |>
  mutate(period = paste(format_year(year_old), "to", format_year(year_new)), .before = 1)

print(cleaning_summary)
print(closures_vs_mergers, width = Inf)
write_csv(cleaning_summary, file.path(output_dir, "registry_cleaning_summary.csv"))
write_csv(closures_vs_mergers, file.path(output_dir, "closures_vs_mergers.csv"))
