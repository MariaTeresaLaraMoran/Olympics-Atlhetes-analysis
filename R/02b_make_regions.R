# 02b_make_regions.R
# Assigns every NOC code to one of five regions (the five Olympic rings) and adds
# `region` to the processed tables. Run from the project root:
#   Rscript R/02b_make_regions.R
# Regions replace the Pareto country groups, which were defined from the response (medals).
# Rule: continental association of the National Olympic Committee (ANOC), except that the
# Russia/USSR lineage (URS, EUN, RUS, ROC, AIN) is its own region:
#   Africa, Americas (North + South America), Asia, Europe, Oceania.
# Codes with no clear region (refugee teams, individual athletes, unknown) = "Mixed or Other".

suppressPackageStartupMessages({ library(dplyr); library(readr); library(tibble) })
source("R/00_region_colors.R")

codes <- function(x) strsplit(x, " ")[[1]]
region_codes <- list(
  Africa = "ALG ANG BDI BEN BOT BUR CAF CGO CHA CIV CMR COD COM CPV DJI EGY ERI ETH GAB GAM GBS GEQ GHA GUI KEN LBA LBR LES MAD MAR MAW MLI MOZ MRI MTN NAM NGR NIG RHO RSA RWA SEN SEY SLE SOM SSD STP SUD SWZ TAN TOG TUN UAR UGA ZAM ZIM",
  Americas = "AHO ANT ARG ARU BAH BAR BER BIZ BOL BRA CAN CAY CHI COL CRC CUB DMA DOM ECU ESA GRN GUA GUY HAI HON ISV IVB JAM LCA MEX NCA NFL PAN PAR PER PUR SKN SUR TTO URU USA VEN VIN WIF",
  Asia = "AFG BAN BHU BRN BRU CAM CHN COR HKG INA IND IRI IRQ JOR JPN KAZ KGZ KOR KSA KUW LAO LBN LIB MAL MAS MDV MGL MYA NBO NEP OMA PAK PHI PLE PRK QAT SGP SRI SYR THA TJK TKM TLS TPE UAE UZB VIE VNM YAR YEM YMD",
  Europe = "ALB AND ARM AUT AZE BEL BIH BLR BOH BUL CRO CRT CYP CZE DEN ESP EST FIN FRA FRG GBR GDR GEO GER GRE HUN IRL ISL ISR ITA KOS LAT LIE LTU LUX MDA MKD MLT MNE MON NED NOR POL POR ROU SAA SCG SMR SRB SUI SVK SLO SWE TCH TUR UKR YUG",
  `Russia / USSR` = "AIN EUN ROC RUS URS",
  Oceania = "ANZ ASA AUS COK FIJ FSM GUM KIR MHL NRU NZL PLW PNG SAM SOL TGA TUV VAN",
  `Mixed or Other` = "EOR IOA ROT UNK"
)

# Codes worth a second look (judgment calls), with the reason
flags <- tribble(
  ~NOC, ~check,
  "TUR", "Transcontinental; placed in Europe (European Olympic Committees and European Gymnastics)",
  "ISR", "Geographically Asia; placed in Europe (European Olympic Committees)",
  "ARM", "Caucasus; placed in Europe (European Olympic Committees)",
  "AZE", "Caucasus; placed in Europe (European Olympic Committees)",
  "GEO", "Caucasus; placed in Europe (European Olympic Committees)",
  "CYP", "Geographically Asia; placed in Europe (European Olympic Committees)",
  "KAZ", "Transcontinental; placed in Asia",
  "RUS", "Russia/USSR lineage kept as its own region (team decision)",
  "URS", "Soviet Union; Russia/USSR lineage region",
  "EUN", "Unified Team (1992); Russia/USSR lineage region",
  "ROC", "Russian Olympic Committee (neutral); Russia/USSR lineage region",
  "AIN", "Individual Neutral Athletes (Russia/Belarus); Russia/USSR lineage region",
  "UAR", "United Arab Republic (Egypt + Syria, 1960) placed in Africa",
  "COR", "Unified Korea team (2018) placed in Asia",
  "ANZ", "Australasia (1908-1912) placed in Oceania",
  "LBN", "Lebanon appears under both LIB and LBN",
  "LIB", "Lebanon appears under both LIB and LBN",
  "MAL", "Malaya, Malaysia lineage, placed in Asia",
  "NBO", "North Borneo, placed in Asia",
  "ASA", "American Samoa placed in Oceania (not Americas)",
  "GUM", "Guam placed in Oceania (not Americas)",
  "EOR", "Refugee team; no region",
  "ROT", "Refugee team; no region",
  "IOA", "Individual Olympic Athletes; no region",
  "UNK", "Unknown; no region"
)

noc_region <- stack(lapply(region_codes, codes)) |>
  as_tibble() |>
  transmute(NOC = as.character(values), region = as.character(ind))

stopifnot(!anyDuplicated(noc_region$NOC))

names_tbl <- read_csv("data/raw/noc_regions.csv", show_col_types = FALSE) |>
  select(NOC, country = region)

noc_region <- noc_region |>
  left_join(names_tbl, by = "NOC") |>
  left_join(flags, by = "NOC") |>
  mutate(region = factor(region, levels = region_levels),
         region_color = unname(region_colors[as.character(region)])) |>
  arrange(region, NOC)

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
write_csv(noc_region, "data/processed/noc_regions_rings.csv")

add_region <- function(path) {
  x <- read_csv(path, show_col_types = FALSE, guess_max = 100000) |>
    select(-any_of(c("region", "region_color")))
  y <- x |> left_join(noc_region |> select(NOC, region, region_color), by = "NOC")
  miss <- y |> filter(is.na(region)) |> count(NOC)
  cat("\n", path, ":", nrow(y), "rows; rows without region:", sum(miss$n), "\n")
  if (nrow(miss) > 0) print(miss)
  write_csv(y, path)
  y
}
ag <- add_region("data/processed/athlete_games.csv")
f_cg <- "data/processed/country_games.csv"   # optional: only if the country table exists
cg <- if (file.exists(f_cg)) add_region(f_cg) else NULL

cat("\nCountry codes per region:\n")
print(count(noc_region, region))
cat("\nAthlete-Games per region:\n")
print(count(ag, region))
if (!is.null(cg)) {
  cat("\nMedals (country-Games table) per region:\n")
  print(cg |> group_by(region) |> summarise(country_games = n(), medals = sum(medals)))
}
cat("\nWrote data/processed/noc_regions_rings.csv (with a `check` column for judgment calls)\n")
