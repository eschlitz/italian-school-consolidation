# Shared functions. This file is loaded by R/01_import_data.R.
# Official source variables keep their original Italian names.

library(dplyr)
library(tidyr)
library(stringr)
library(readr)
library(readxl)

# ---- Text helpers ------------------------------------------------------------

# Upper-case, trimmed text; uninformative values become NA
clean_text <- function(x) {
  x <- toupper(trimws(as.character(x)))
  x[x %in% c("", "NA", "N/A", "NULL", "NON DISPONIBILE")] <- NA_character_
  x
}

# Six-digit Istat municipality code, keeping leading zeros
clean_istat <- function(x) {
  x <- str_remove_all(as.character(x), "[^0-9]")
  x[x %in% ""] <- NA_character_
  str_pad(x, width = 6, side = "left", pad = "0")
}

# "202627" -> "2026/27"
format_year <- function(year) paste0(substr(year, 1, 4), "/", substr(year, 5, 6))

# Find one column by regular expression, ignoring case and line breaks
pick_column <- function(df, pattern, file) {
  hit <- which(str_detect(str_squish(names(df)), regex(pattern, ignore_case = TRUE)))
  if (length(hit) != 1) {
    stop("Expected one column matching '", pattern, "' in ", file,
         ", found ", length(hit), ".", call. = FALSE)
  }
  df[[hit]]
}

add_percent <- function(df) mutate(df, percent = 100 * n / sum(n))

# ---- Import ------------------------------------------------------------------

registry_columns <- c(
  "CODICEISTITUTORIFERIMENTO", "DENOMINAZIONEISTITUTORIFERIMENTO",
  "CODICESCUOLA", "DENOMINAZIONESCUOLA", "CAPSCUOLA", "CODICECOMUNESCUOLA",
  "DESCRIZIONECARATTERISTICASCUOLA", "DESCRIZIONETIPOLOGIAGRADOISTRUZIONESCUOLA",
  "INDICAZIONESEDEDIRETTIVO", "INDICAZIONESEDEOMNICOMPRENSIVO", "SEDESCOLASTICA"
)

registry_file <- function(year, dir) {
  files <- sort(list.files(
    dir, pattern = paste0("^SCUANAGRAFESTAT", year, "[0-9]{8}\\.csv$"),
    full.names = TRUE, ignore.case = TRUE
  ))
  if (length(files) > 1) message(year, ": several releases found, using the latest.")
  if (length(files) == 0) NA_character_ else files[length(files)]
}

read_registry <- function(year, dir) {
  file <- registry_file(year, dir)
  if (is.na(file)) stop("No SCUANAGRAFESTAT file for ", year, " in ", dir, call. = FALSE)
  df <- read_csv(file, col_types = cols(.default = col_character()),
                 col_select = any_of(registry_columns), progress = FALSE)
  missing <- setdiff(registry_columns, names(df))
  if (length(missing) > 0) {
    stop("Missing columns in ", basename(file), ": ", paste(missing, collapse = ", "),
         call. = FALSE)
  }
  mutate(df, across(everything(), clean_text))
}

# Translate the official institution types; all remaining types are upper secondary
translate_institution_type <- function(x) {
  x <- clean_text(x)
  case_when(
    is.na(x)                      ~ NA_character_,
    x == "ISTITUTO COMPRENSIVO"   ~ "Comprehensive institute",
    x == "CPIA"                   ~ "Adult education centre",
    x == "DIREZIONE DIDATTICA"    ~ "Primary school directorate",
    x %in% c("CONVITTO NAZIONALE", "EDUCANDATO") ~ "State boarding school",
    x == "SCUOLA PRIMO GRADO"     ~ "Lower secondary school",
    TRUE                          ~ "Upper secondary school"
  )
}

read_bands <- function(year, dir) {
  file <- file.path(dir, paste0("complexity_bands_", year, ".csv"))
  # na = "" keeps the province abbreviation "NA" (Naples), if abbreviations are used
  df <- read_csv2(file, col_types = cols(.default = col_character()), na = "",
                  progress = FALSE)
  name_column <- str_which(names(df), regex("^denominazione", ignore_case = TRUE))
  tibble(
    school_year      = format_year(year),
    institute_code   = clean_text(pick_column(df, "^codice scuola$", file)),
    institute_name   = if (length(name_column) > 0) df[[name_column[1]]] else NA_character_,
    region           = pick_column(df, "^regione$", file),
    province         = pick_column(df, "^provincia$", file),
    institution_type = translate_institution_type(
      pick_column(df, "^tipologia istituzione scolastica$", file)),
    complexity_band  = clean_text(pick_column(df, "^fascia", file))
  )
}

# ---- Municipalities ----------------------------------------------------------

# One row per cadastral code: Istat code, population, mountain status
build_municipalities <- function(cadastral_codes, dir, merged_codes, merged_istat,
                                 merged_population) {
  # Cadastral code -> Istat code
  file  <- file.path(dir, "Elenco-comuni-italiani.xlsx")
  codes <- suppressMessages(read_excel(file, col_types = "text"))
  codes <- tibble(
    cadastral_code = clean_text(pick_column(codes, "^codice catastale del comune$", file)),
    istat_code     = clean_istat(pick_column(codes, "^codice comune formato alfanumerico$", file))
  ) |>
    filter(!is.na(cadastral_code)) |>
    distinct(cadastral_code, .keep_all = TRUE)

  # Resident population (age code 999 = all ages); skips a title line, if present
  file   <- file.path(dir, "POSAS_2026_it_Comuni.csv")
  header <- str_which(read_lines(file, n_max = 10), regex("codice comune", ignore_case = TRUE))[1]
  if (is.na(header)) stop("No header line found in ", file, call. = FALSE)
  population <- read_delim(file, delim = ";", skip = header - 1, trim_ws = TRUE,
                           col_types = cols(.default = col_character()), progress = FALSE)
  population <- tibble(
    istat_code = clean_istat(pick_column(population, "^codice comune$", file)),
    age        = trimws(pick_column(population, "^et", file)),
    population = as.numeric(pick_column(population, "^totale$", file))
  ) |>
    filter(age == "999") |>
    distinct(istat_code, .keep_all = TRUE) |>
    select(-age)

  # Municipal code changes
  file    <- file.path(dir, "municipal_changes.csv")
  changes <- read_delim(file, delim = ";", trim_ws = TRUE,
                        col_types = cols(.default = col_character()), progress = FALSE)
  changes <- tibble(
    linked_code      = clean_istat(pick_column(changes, "^codice comune$", file)),
    istat_code       = clean_istat(pick_column(changes, "^codice comune associato$", file)),
    linked_cadastral = clean_text(pick_column(changes, "^codice catasto associato$", file))
  ) |>
    filter(!is.na(linked_code), !is.na(istat_code))

  # Mountain status
  file     <- file.path(dir, "municipal_services_2026.xlsx")
  mountain <- suppressMessages(read_excel(file, col_types = "text"))
  mountain <- tibble(
    istat_code = clean_istat(pick_column(mountain, "^codice comune$", file)),
    status     = clean_text(pick_column(mountain, "^montano$", file))
  ) |>
    transmute(istat_code, mountain = case_when(status == "Y" ~ TRUE, status == "N" ~ FALSE)) |>
    filter(!is.na(istat_code)) |>
    distinct(istat_code, .keep_all = TRUE)

  base <- tibble(cadastral_code = unique(na.omit(cadastral_codes))) |>
    left_join(codes, by = "cadastral_code") |>
    mutate(istat_code = if_else(cadastral_code %in% merged_codes, merged_istat, istat_code))

  # Population fallback: use the linked code if it is unique, or if it is the
  # only one with the same cadastral code
  population_fallback <- base |>
    inner_join(changes, by = "istat_code", relationship = "many-to-many") |>
    group_by(cadastral_code) |>
    summarise(
      n_codes  = n_distinct(linked_code),
      n_exact  = n_distinct(linked_code[linked_cadastral %in% cadastral_code]),
      any_code = first(linked_code),
      exact    = first(linked_code[linked_cadastral %in% cadastral_code])
    ) |>
    transmute(cadastral_code,
              linked_code = case_when(n_codes == 1 ~ any_code, n_exact == 1 ~ exact)) |>
    left_join(population, by = c("linked_code" = "istat_code")) |>
    select(cadastral_code, fallback_population = population)

  # Mountain fallback: only codes that appear once in the changes file
  mountain_fallback <- changes |>
    add_count(istat_code) |>
    filter(n == 1) |>
    left_join(mountain, by = c("linked_code" = "istat_code")) |>
    select(istat_code, fallback_mountain = mountain)

  base |>
    left_join(population, by = "istat_code") |>
    left_join(population_fallback, by = "cadastral_code") |>
    left_join(mountain, by = "istat_code") |>
    left_join(mountain_fallback, by = "istat_code") |>
    transmute(
      cadastral_code, istat_code,
      population = if_else(istat_code %in% merged_istat, merged_population,
                           coalesce(population, fallback_population)),
      mountain   = coalesce(mountain, fallback_mountain)
    )
}

# ---- Closures vs mergers -----------------------------------------------------

# Give each reference code a status and a head institute:
#   kept       has its own head office, or is linked to an institute that has one
#   excluded   boarding schools, or codes linked only to them
#   unassigned no head office found
assign_head_institute <- function(registry) {
  groups <- registry |>
    group_by(code = CODICEISTITUTORIFERIMENTO) |>
    summarise(
      has_head = any(INDICAZIONESEDEDIRETTIVO %in% "SI"),
      boarding = all(
        str_detect(coalesce(DESCRIZIONECARATTERISTICASCUOLA, ""), "CONVITTO|EDUCANDATO") |
          str_detect(coalesce(DESCRIZIONETIPOLOGIAGRADOISTRUZIONESCUOLA, ""), "CONVITTO|EDUCANDATO")
      ) | any(str_detect(coalesce(DENOMINAZIONEISTITUTORIFERIMENTO, ""), "CONVITTO|CONV\\."))
    )
  excluded <- groups$code[groups$boarding]
  heads    <- setdiff(groups$code[groups$has_head], excluded)

  # Codes without a head office: follow the "omnicomprensivo" link.
  # With several links, the first valid head institute is used.
  links <- registry |>
    filter(!CODICEISTITUTORIFERIMENTO %in% c(excluded, heads),
           INDICAZIONESEDEOMNICOMPRENSIVO %in% groups$code) |>
    distinct(code = CODICEISTITUTORIFERIMENTO, target = INDICAZIONESEDEOMNICOMPRENSIVO) |>
    mutate(link_status = case_when(target %in% heads    ~ "kept",
                                   target %in% excluded ~ "excluded",
                                   TRUE                 ~ "unassigned")) |>
    arrange(match(link_status, c("kept", "excluded", "unassigned"))) |>
    distinct(code, .keep_all = TRUE)

  assignment <- groups |>
    left_join(links, by = "code") |>
    transmute(
      code,
      status = case_when(code %in% excluded ~ "excluded",
                         code %in% heads    ~ "kept",
                         TRUE               ~ coalesce(link_status, "unassigned")),
      head_institute = case_when(code %in% heads  ~ code,
                                 status == "kept" ~ target)
    )
  left_join(registry, assignment, by = c("CODICEISTITUTORIFERIMENTO" = "code"))
}

# One row per active school site (adult education centres are always active)
active_sites <- function(assigned) {
  assigned |>
    filter(status == "kept", !is.na(CODICESCUOLA)) |>
    group_by(CODICESCUOLA) |>
    summarise(
      active = any(
        SEDESCOLASTICA %in% "SI" |
          str_detect(coalesce(DENOMINAZIONESCUOLA, ""), "CPIA") |
          str_detect(coalesce(DENOMINAZIONEISTITUTORIFERIMENTO, ""), "CPIA")
      ),
      institute = first(head_institute)
    ) |>
    filter(active) |>
    select(-active)
}

# Split the net change in institutes into net closures and net mergers
decompose_change <- function(sites_old, sites_new) {
  shared <- inner_join(sites_old, sites_new, by = "CODICESCUOLA", suffix = c("_old", "_new"))
  tibble(
    institutes_old     = n_distinct(sites_old$institute),
    institutes_new     = n_distinct(sites_new$institute),
    net_decrease       = institutes_old - institutes_new,
    without_continuity = institutes_old - n_distinct(shared$institute_old),
    newly_created      = institutes_new - n_distinct(shared$institute_new),
    net_closures       = without_continuity - newly_created,
    net_mergers        = n_distinct(shared$institute_old) - n_distinct(shared$institute_new)
  )
}

# ---- Institute profile -------------------------------------------------------

# Registry rows of each institute: direct reference code, plus the codes that
# name it as their "omnicomprensivo" head
institute_rows <- function(institute_codes, registry) {
  registry <- mutate(registry, row = row_number())
  linked <- registry |>
    filter(INDICAZIONESEDEOMNICOMPRENSIVO %in% institute_codes) |>
    distinct(institute_code = INDICAZIONESEDEOMNICOMPRENSIVO, CODICEISTITUTORIFERIMENTO)
  tibble(institute_code = unique(na.omit(institute_codes))) |>
    mutate(CODICEISTITUTORIFERIMENTO = institute_code) |>
    bind_rows(filter(linked, !is.na(CODICEISTITUTORIFERIMENTO))) |>
    distinct() |>
    inner_join(registry, by = "CODICEISTITUTORIFERIMENTO", relationship = "many-to-many") |>
    distinct(institute_code, row, .keep_all = TRUE)
}

# Missing information is reported as NA, never guessed
profile_institutes <- function(institute_codes, registry, municipalities) {
  institute_rows(institute_codes, registry) |>
    mutate(is_site = SEDESCOLASTICA %in% "SI") |>
    left_join(municipalities, by = c("CODICECOMUNESCUOLA" = "cadastral_code")) |>
    group_by(institute_code) |>
    summarise(
      n_sites          = n_distinct(CODICESCUOLA[is_site], na.rm = TRUE),
      n_municipalities = n_distinct(CODICECOMUNESCUOLA[is_site], na.rm = TRUE),
      n_postal_codes   = n_distinct(CAPSCUOLA[is_site], na.rm = TRUE),
      known            = n_municipalities > 0 &
        !anyNA(population[is_site & !is.na(CODICECOMUNESCUOLA)]),
      min_population   = if (known) min(population[is_site], na.rm = TRUE) else NA_real_,
      max_population   = if (known) max(population[is_site], na.rm = TRUE) else NA_real_,
      has_mountain_site = if (!any(is_site) || anyNA(mountain[is_site])) NA
                          else any(mountain[is_site])
    ) |>
    select(-known)
}

# Distribution of a count, with an open top class (for example "5+")
count_classes <- function(x, top) {
  x <- x[!is.na(x) & x > 0]
  labels <- c(as.character(seq_len(top - 1)), paste0(top, "+"))
  tibble(class = factor(labels[pmin(x, top)], levels = labels)) |>
    count(class, .drop = FALSE) |>
    add_percent()
}
