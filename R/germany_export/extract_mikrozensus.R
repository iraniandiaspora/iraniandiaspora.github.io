# Extract Iran rows from Mikrozensus 2025 Erstergebnisse .xlsx into tidy CSVs
# Run from the deployment repo root:
#   Rscript R/germany_export/extract_mikrozensus.R
#
# Input:  ../_data/germany/mikrozensus_2025/mikrozensus_2025_erstergebnisse.xlsx
#         (20 MB xlsx from Destatis, stored in the shared Dropbox _data dir)
#
# Vintage bump 2026-05-31 (Mikrozensus 2024 -> 2025 Erstergebnisse). The 2025
# edition kept the csv-12211-NN table numbers stable but made three changes:
#   1. Iran is relabelled "Iran, Islamische Republik" (was "Iran").
#   2. A JAHR (year) dimension was added as the first variable; the
#      Erstergebnisse carry a single year, but read_mz_sheet defensively keeps
#      only the latest year if more than one appears.
#   3. Most tables are now split into three sheets (total + male + female);
#      we read the "total" sheet (the same -NN numbers as before).
# Headline category strings (table 53) and the duration/employment/income
# bucket labels (tables 08/38) are unchanged from 2024.
# Output: data/germany/*.csv (one per dashboard chart, checked into this repo)
#
# Mikrozensus CSV-sheet schema:
#   Statistik_Code | Statistik_Label | VARIABLE_0 | VALUE_0 | VARIABLE_1 | VALUE_1 |
#   VARIABLE_2 | VALUE_2 | [VARIABLE_3 | VALUE_3] | value_col | Qualitaetskennzeichen
# Values are in thousands of persons. "/" = suppressed (<5k). "()" flag = low reliability.

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
})

f <- "../_data/germany/mikrozensus_2025/mikrozensus_2025_erstergebnisse.xlsx"
out_dir <- "data/germany"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# --- Helper: read a csv-12211-NN sheet into a tidy tibble ---
# 12-col tables have VAR_3/VAL_3; 10-col tables do not.
read_mz_sheet <- function(sheet) {
  d <- suppressMessages(suppressWarnings(
    read_excel(f, sheet = sheet, col_names = FALSE, progress = FALSE)
  ))
  # Drop header row
  hdr <- as.character(unlist(d[1, ]))
  d <- d[-1, ]

  # Last two cols are always value + Qualitaetskennzeichen
  nc <- ncol(d)
  value_col <- hdr[nc - 1]
  # Normalize column names
  base_names <- c("code", "stat", "v0", "val0", "v1", "val1", "v2", "val2")
  if (nc == 12) {
    names(d) <- c(base_names, "v3", "val3", "value", "qk")
  } else if (nc == 10) {
    names(d) <- c(base_names, "value", "qk")
    d$v3 <- NA_character_
    d$val3 <- NA_character_
  } else stop("Unexpected col count ", nc, " in sheet ", sheet)

  # Drop "Ende der Tabelle." and any blank rows
  d <- d[!is.na(d$code), ]
  d <- d[d$code != "Ende der Tabelle.", ]

  # 2025 edition adds a JAHR dimension in val0. The Erstergebnisse carry a
  # single year, but keep only the latest if more than one is ever present.
  yrs <- unique(suppressWarnings(as.integer(d$val0)))
  yrs <- yrs[!is.na(yrs)]
  if (length(yrs) > 1) {
    d <- d[suppressWarnings(as.integer(d$val0)) == max(yrs), ]
  }

  # Parse value: "/" -> NA, "-" -> 0, strip parentheses markers, convert to integer (thousands)
  d$value_raw <- d$value
  d$value_k <- suppressWarnings(as.numeric(d$value))  # thousands
  d$suppressed <- d$value_raw == "/"
  d$low_rel <- !is.na(d$qk) & grepl("\\(\\)", d$qk)

  d$value_col <- value_col
  d$sheet <- sheet
  d
}

# Filter to Iran rows. Iran can appear in val2 (10-col tables) or val3 (12-col tables).
# 2025 edition relabelled the Geburtsland value "Iran" -> "Iran, Islamische Republik".
iran_only <- function(d) {
  d %>% filter(grepl("^Iran, Islamische Republik", val2) |
               grepl("^Iran, Islamische Republik", val3))
}

# Gen label helper: the migration-status split lives in val2 (12-col tables).
# 1st gen: "Bevölkerung mit eigener Migrationserfahrung"
# Total (1st+2nd): "Bevölkerung mit Migrationshintergrund"
gen_label <- function(val2) {
  case_when(
    grepl("eigener Migrationserfahrung", val2) ~ "first_gen",
    grepl("Migrationshintergrund", val2)       ~ "all_gens",
    TRUE ~ NA_character_
  )
}

cat("Reading Mikrozensus xlsx ...\n")

# ---------------------------------------------------------
# 1. HEADLINE: total + gen split + citizenship (from 12211-53)
# ---------------------------------------------------------
# Table 53 gives us total pop by (migration-status × Geburtsland).
# For Iran: Bevölkerung mit Migrationshintergrund zusammen = 319, Deutsche = 167,
# Ausländer = 152, mit eigener Migrationserfahrung = 250, ohne = 69.
t53 <- read_mz_sheet("csv-12211-53") %>% iran_only()
headline <- t53 %>%
  mutate(category = case_when(
    val1 == "Bevölkerung mit Migrationshintergrund zusammen" ~ "total",
    val1 == "Deutsche" ~ "german_citizens",
    val1 == "Ausländer/-innen" ~ "foreign_citizens",
    val1 == "mit eigener Migrationserfahrung" ~ "first_gen",
    val1 == "ohne Migrationserfahrung" ~ "second_gen",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(category)) %>%
  select(category, value_thousands = value_k)
# Guard (2026-12-14): labels are matched as exact strings, so a relabelled or
# missing row would otherwise drop out silently.
stopifnot(setequal(headline$category,
                   c("total", "german_citizens", "foreign_citizens",
                     "first_gen", "second_gen")),
          nrow(headline) == 5, !anyNA(headline$value_thousands))
write.csv(headline, file.path(out_dir, "de_headline.csv"), row.names = FALSE)
cat("  de_headline.csv (", nrow(headline), " rows)\n", sep = "")

# ---------------------------------------------------------
# 2. BUNDESLAND map (16 states) from 12211-14
# ---------------------------------------------------------
# val1 = admin unit, but includes "Deutschland", "Früheres Bundesgebiet mit Berlin",
# "Neue Länder ohne Berlin" -- filter those out.
laender <- c(
  "Baden-Württemberg", "Bayern", "Berlin", "Brandenburg", "Bremen", "Hamburg",
  "Hessen", "Mecklenburg-Vorpommern", "Niedersachsen", "Nordrhein-Westfalen",
  "Rheinland-Pfalz", "Saarland", "Sachsen", "Sachsen-Anhalt",
  "Schleswig-Holstein", "Thüringen"
)
bund <- read_mz_sheet("csv-12211-14") %>% iran_only()
bund_out <- bund %>%
  mutate(gen = gen_label(val2)) %>%
  filter(val1 %in% laender, !is.na(gen)) %>%
  select(land = val1, gen, value_k, suppressed, low_rel)
stopifnot(nrow(bund_out) == 2 * length(laender))  # 16 states x 2 generation rows
write.csv(bund_out, file.path(out_dir, "de_bundesland.csv"), row.names = FALSE)
cat("  de_bundesland.csv (", nrow(bund_out), " rows)\n", sep = "")

# ---------------------------------------------------------
# 3. SCHOOL QUALIFICATION (Abitur etc.) from 12211-21
# ---------------------------------------------------------
school <- read_mz_sheet("csv-12211-21") %>% iran_only()
school_out <- school %>%
  mutate(gen = gen_label(val2)) %>%
  filter(!is.na(gen)) %>%
  select(school_level = val1, gen, value_k, suppressed, low_rel)
write.csv(school_out, file.path(out_dir, "de_school.csv"), row.names = FALSE)
cat("  de_school.csv (", nrow(school_out), " rows)\n", sep = "")

# ---------------------------------------------------------
# 4. PROFESSIONAL/ACADEMIC QUALIFICATION from 12211-24
# ---------------------------------------------------------
prof <- read_mz_sheet("csv-12211-24") %>% iran_only()
prof_out <- prof %>%
  mutate(gen = gen_label(val2)) %>%
  filter(!is.na(gen)) %>%
  select(prof_level = val1, gen, value_k, suppressed, low_rel)
write.csv(prof_out, file.path(out_dir, "de_profqual.csv"), row.names = FALSE)
cat("  de_profqual.csv (", nrow(prof_out), " rows)\n", sep = "")

# ---------------------------------------------------------
# 5. EMPLOYMENT / INDUSTRY / INCOME from 12211-38
# ---------------------------------------------------------
# val1 has all employment dimensions mashed into one column. Tag each row by
# logical section so the builder can pick out what it wants.
emp <- read_mz_sheet("csv-12211-38") %>% iran_only()
emp_out <- emp %>%
  mutate(
    gen = gen_label(val2),
    section = case_when(
      val1 %in% c("Bevölkerung insgesamt", "Erwerbspersonen zusammen",
                  "Erwerbstätige", "Erwerbslose", "Nichterwerbspersonen") ~ "status",
      val1 %in% c("Erwerbstätige nach Stellung im Beruf Selbstständige",
                  "mithelfende Familienangehörige", "Beamte/-innen",
                  "Angestellte, Arbeiter/-innen", "Auszubildende") ~ "stellung",
      val1 %in% c("Land- und Forstwirtschaft, Fischerei",
                  "Produzierendes Gewerbe, Baugewerbe",
                  "Handel, Gastgewerbe und Verkehr",
                  "Öffentliche Verwaltung",
                  "Sonstige Dienstleistungen") ~ "industry",
      val1 %in% c("Erwerbstätige mit Angabe zum Nettoeinkommmen von ... bis unter ... Euro unter 500",
                  "500 - 1 000", "1 000 - 1 500", "1 500 - 2 000", "2 000 - 2 500",
                  "2 500 - 3 000", "3 000 - 3 500", "3 500 und mehr", "Kein Einkommen") ~ "income",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(gen), !is.na(section)) %>%
  select(section, category = val1, gen, value_k, suppressed, low_rel)
# Guard (2026-12-14): every matched label appears once per generation row. The
# income label carries Destatis's own spelling "Nettoeinkommmen"; if Destatis
# corrects it, this stops here instead of losing the under-500 band.
stopifnot(identical(as.integer(table(emp_out$section)[c("income", "industry", "status", "stellung")]),
                    c(18L, 10L, 10L, 10L)))
write.csv(emp_out, file.path(out_dir, "de_employment.csv"), row.names = FALSE)
cat("  de_employment.csv (", nrow(emp_out), " rows)\n", sep = "")

# (Table 30 household income skipped: its Iran breakout does not split by generation
#  — the dashboard's income chart uses individual-level data from table 38 instead.)

# ---------------------------------------------------------
# 6. LANGUAGE AT HOME from 12211-47
# ---------------------------------------------------------
lang <- read_mz_sheet("csv-12211-47") %>% iran_only()
lang_out <- lang %>%
  mutate(gen = gen_label(val2)) %>%
  filter(!is.na(gen)) %>%
  select(language = val1, gen, value_k, suppressed, low_rel)
write.csv(lang_out, file.path(out_dir, "de_language.csv"), row.names = FALSE)
cat("  de_language.csv (", nrow(lang_out), " rows)\n", sep = "")

# ---------------------------------------------------------
# 7. IMMIGRATION MOTIVE from 12211-50 (1st-gen immigrants only)
# ---------------------------------------------------------
# 10-col table: val1 = motive, val2 = Iran. Only 1st gen since Zugewanderte.
motive <- read_mz_sheet("csv-12211-50") %>% iran_only()
motive_out <- motive %>%
  select(motive = val1, value_k, suppressed, low_rel)
write.csv(motive_out, file.path(out_dir, "de_motive.csv"), row.names = FALSE)
cat("  de_motive.csv (", nrow(motive_out), " rows)\n", sep = "")

# ---------------------------------------------------------
# 8. RESIDENCE DURATION from 12211-08
# ---------------------------------------------------------
# 10-col table: val1 has both "Alter bei Einreise" bins (age at arrival) and
# "mit einer Aufenthaltsdauer..." bins (years of residence in Germany), val2 = Iran.
# Zugewanderte (first-gen immigrants) only. Used to build the duration chart
# on the immigration page, replacing the IW/BA third-party source.
t08 <- read_mz_sheet("csv-12211-08") %>% iran_only()
dur_bins_map <- c(
  "mit einer Aufenthaltsdauer von ... bis unter ... Jahren  unter 5" = "under_5",
  "5 bis unter 10" = "5_to_10",
  "10 bis unter 15" = "10_to_15",
  "15 bis unter 20" = "15_to_20",
  "20 bis unter 25" = "20_to_25",
  "25 bis unter 30" = "25_to_30",
  "30 bis unter 40" = "30_to_40",
  "40 und mehr" = "40_plus"
)
# The 5_to_10..40_plus labels are reused by age-at-entry rows (same text).
# Duration rows come AFTER the "mit einer Aufenthaltsdauer..." anchor row; age rows
# come after "Alter bei Einreise von ... Insgesamt". Walk rows in order to tag.
dur_rows <- t08 %>% arrange(as.integer(rownames(t08)))
section <- NA_character_
tagged <- character(nrow(dur_rows))
for (i in seq_len(nrow(dur_rows))) {
  v1 <- dur_rows$val1[i]
  if (grepl("^Alter bei Einreise", v1)) {
    section <- "age_at_entry"
  } else if (grepl("^mit einer Aufenthaltsdauer", v1)) {
    section <- "duration"
  }
  tagged[i] <- section
}
dur_rows$section <- tagged

duration_out <- dur_rows %>%
  filter(section == "duration") %>%
  mutate(bucket = case_when(
    grepl("^mit einer Aufenthaltsdauer.*unter 5$", val1) ~ "under_5",
    val1 == "5 bis unter 10" ~ "5_to_10",
    val1 == "10 bis unter 15" ~ "10_to_15",
    val1 == "15 bis unter 20" ~ "15_to_20",
    val1 == "20 bis unter 25" ~ "20_to_25",
    val1 == "25 bis unter 30" ~ "25_to_30",
    val1 == "30 bis unter 40" ~ "30_to_40",
    val1 == "40 und mehr" ~ "40_plus",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(bucket)) %>%
  select(bucket, value_k, suppressed, low_rel)
stopifnot(nrow(duration_out) == 8, !anyDuplicated(duration_out$bucket))
write.csv(duration_out, file.path(out_dir, "de_duration.csv"), row.names = FALSE)
cat("  de_duration.csv (", nrow(duration_out), " rows)\n", sep = "")

# ---------------------------------------------------------
# 9. NATURALIZATION FLOW from 12211-19
# ---------------------------------------------------------
# 10-col table: val1 = year of naturalization, val2 = prior citizenship = Iran.
nat <- read_mz_sheet("csv-12211-19") %>% iran_only()
nat_out <- nat %>%
  select(year_band = val1, value_k, suppressed, low_rel)
write.csv(nat_out, file.path(out_dir, "de_naturalization.csv"), row.names = FALSE)
cat("  de_naturalization.csv (", nrow(nat_out), " rows)\n", sep = "")

cat("\nDone. All outputs in ", out_dir, "\n", sep = "")
