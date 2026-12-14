# Extract Austria Iran-born trend from Eurostat + UN Migrant Stock.
# Run from deployment repo root:
#   Rscript R/at_export/extract_eurostat_at.R
#
# Input:  data/europe/iran_born_combined.csv, data/global/stocks_countries.csv
# Output: data/austria/at_trend.csv
#
# Bundesland data (at_bundesland.csv) is from Eurostat Census 2021 table
# CENS_21COB_R3 (population by country of birth, NUTS-3 regions).
# API call:
#   https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/CENS_21COB_R3?geo=AT11&geo=AT12&geo=AT13&geo=AT21&geo=AT22&geo=AT31&geo=AT32&geo=AT33&geo=AT34&c_birth=IR&sex=T&age=TOTAL&unit=NR
# This is static census data (reference year 2021) — no need to re-extract
# unless Austria publishes a new census.

cat("Extracting Austria from Eurostat + UN...\n")

combined <- read.csv("data/europe/iran_born_combined.csv",
                     stringsAsFactors = FALSE)
at <- combined[combined$geo == "AT", ]

# Add UN 1990, 1995, 2000 data points
un <- read.csv("data/global/stocks_countries.csv", stringsAsFactors = FALSE)
un_at <- un[grepl("Austria", un$destination), ]
if (nrow(un_at) > 0) {
  un_pts <- data.frame(year = c(1990L, 1995L, 2000L),
    iran_born = c(un_at$X1990, un_at$X1995, un_at$X2000))
  un_pts <- un_pts[!un_pts$year %in% at$year, ]
  un_df <- data.frame(year = un_pts$year, value = un_pts$iran_born, stringsAsFactors = FALSE)
  at_slim <- data.frame(year = as.integer(at$year), value = as.integer(at$value), stringsAsFactors = FALSE)
  at_slim <- rbind(un_df, at_slim)
}

if (exists("at_slim")) at <- at_slim
at <- at[order(at$year), ]

out <- data.frame(year = as.integer(at$year),
                  iran_born = as.integer(at$value))

# Eurostat has no Austrian value for 2010-2011. The gap stays a gap: the chart
# connects 2009 to 2012 with a line and shows markers only where data exists
# (interpolated points removed 2026-12-14, Kevan's ruling).

dir.create("data/austria", showWarnings = FALSE, recursive = TRUE)
write.csv(out, "data/austria/at_trend.csv", row.names = FALSE)

cat(sprintf("  Wrote %d rows to data/austria/at_trend.csv\n", nrow(out)))
cat(sprintf("  Year range: %d-%d\n", min(out$year), max(out$year)))
cat(sprintf("  Latest value: %s\n", format(out$iran_born[nrow(out)], big.mark = ",")))
cat("  Done\n")
