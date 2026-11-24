# =============================================================================
# 01b_fix_medals_olympedia.R: repairs medals and country codes (NOC) in the
# 2018-2024 extension using Olympedia's event result pages.
#
# Why: in athlete_events_2018_2024.csv (from the olympicAthletes package) about
# 25% of medals are missing and about 9% of rows have no Team / NOC. Olympedia
# is the package's own source, and its result pages list, for every event, the
# athletes with their country and, for the top 3, the medal.
#
# Input:  data/raw/athlete_events_2018_2024.csv      (from 01_build_extended_data.R)
# Output: data/raw/athlete_events_2018_2024_fixed.csv (same 15 columns)
#         data/raw/olympedia_results_2018_2024.csv    (parsed Olympedia rows)
#
# It makes about 1,000 requests (1 second apart) and takes roughly 20 to 30 minutes
# the first time. It prints progress all the time; do not press Ctrl+C. Every event page is cached in data/raw/olympedia_cache/, so you can
# stop and run it again without starting over. Please check Olympedia's terms of
# use and keep the 1-second pause. Credit: https://www.olympedia.org
# =============================================================================
source(file.path("R", "00_setup.R"))

for (p in c("rvest", "stringr", "stringi", "purrr")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
suppressPackageStartupMessages({
  library(rvest)
  library(stringr)
  library(purrr)
})

base_url <- "https://www.olympedia.org"
editions <- tibble(edition = c(60, 61, 62, 63),
                   Games   = c("2018 Winter", "2020 Summer", "2022 Winter", "2024 Summer"))

f_ext   <- file.path(path_raw, "athlete_events_2018_2024.csv")
f_fixed <- file.path(path_raw, "athlete_events_2018_2024_fixed.csv")
f_parsed <- file.path(path_raw, "olympedia_results_2018_2024.csv")
cache_dir <- file.path(path_raw, "olympedia_cache")
dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)

if (!file.exists(f_ext)) stop("Run R/01_build_extended_data.R first.")

# ---- Helpers -------------------------------------------------------------------
fetch_html <- function(path, tries = 3) {
  for (i in seq_len(tries)) {
    Sys.sleep(1)
    res <- tryCatch(read_html(paste0(base_url, path)), error = function(e) NULL)
    if (!is.null(res)) return(res)
    Sys.sleep(3 * i)
  }
  warning("Could not read ", path)
  NULL
}

# Lowercase, no accents, letters only (so "Kim U-Jin" and "KIM Ujin" match)
norm <- function(x) {
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  x <- tolower(x)
  str_squish(str_replace_all(x, "[^a-z ]", ""))
}

# ---- 1. List the events of each edition ---------------------------------------------
get_events <- function(edition, games) {
  home  <- fetch_html(paste0("/editions/", edition))
  hrefs <- html_attr(html_elements(home, "a"), "href")
  hrefs <- hrefs[!is.na(hrefs)]
  sport_paths <- unique(hrefs[str_detect(hrefs, paste0("^/editions/", edition, "/sports/[A-Z0-9]+$"))])
  cat(games, ": ", length(sport_paths), " sports\n", sep = "")

  map_dfr(sport_paths, function(sp) {
    pg   <- fetch_html(sp)
    cat("  ", games, sp, "\n")
    disc <- str_squish(html_text2(html_element(pg, "h1")))
    disc <- str_squish(str_remove(disc, "\\s+at the\\s.*$"))
    a    <- html_elements(pg, "a[href^='/results/']")
    tibble(Games = games, discipline = disc,
           url   = html_attr(a, "href"),
           title = str_squish(html_text2(a))) %>%
      filter(title != "") %>%
      distinct(url, .keep_all = TRUE)
  })
}

# One cache file per edition, so an interrupted run keeps what it already listed
cat("Listing events (about 3 minutes, one line per sport; please do not press Ctrl+C)...\n")
ol_events <- map2_dfr(editions$edition, editions$Games, function(ed, g) {
  f <- file.path(cache_dir, paste0("events_", ed, ".rds"))
  if (file.exists(f)) return(readRDS(f))
  res <- get_events(ed, g)
  saveRDS(res, f)
  res
})
cat("Olympedia events found:", nrow(ol_events), "\n")
print(count(ol_events, Games))

# ---- 2. Parse each event result page (cached) ------------------------------------------
# A page has rows (tr). A row with a country link starts a new entry (an
# individual, a pair or a team head). A row with only athlete links is the list
# of members of the last team head. The medal is the cell text Gold/Silver/Bronze.
parse_result <- function(path) {
  pg <- fetch_html(path)
  if (is.null(pg)) return(NULL)
  cur_noc <- NA_character_; cur_medal <- NA_character_
  out <- list()
  for (r in html_elements(pg, "tr")) {
    hrefs <- html_attr(html_elements(r, "a"), "href")
    hrefs <- hrefs[!is.na(hrefs)]
    ctry  <- str_match(hrefs, "^/countries/([A-Z0-9]+)$")[, 2]
    ctry  <- ctry[!is.na(ctry)]
    cells <- str_squish(html_text2(html_elements(r, "td")))
    medal <- cells[cells %in% c("Gold", "Silver", "Bronze")]
    medal <- if (length(medal) > 0) medal[1] else NA_character_
    if (length(ctry) > 0) { cur_noc <- ctry[1]; cur_medal <- medal }
    ath <- html_elements(r, "a[href^='/athletes/']")
    if (length(ath) > 0) {
      out[[length(out) + 1]] <- tibble(
        athlete_url  = html_attr(ath, "href"),
        athlete_name = str_squish(html_text2(ath)),
        NOC   = if (length(ctry) > 0) ctry[1] else cur_noc,
        Medal = if (length(ctry) > 0) medal else cur_medal)
    }
  }
  if (length(out) == 0) return(tibble(athlete_url = character(), athlete_name = character(),
                                      NOC = character(), Medal = character()))
  bind_rows(out) %>%
    group_by(athlete_url, athlete_name) %>%
    summarise(NOC   = first(na.omit(NOC)),
              Medal = first(na.omit(Medal)),
              .groups = "drop")
}

n <- nrow(ol_events)
results <- vector("list", n)
for (i in seq_len(n)) {
  f_cache <- file.path(cache_dir, paste0(basename(ol_events$url[i]), ".rds"))
  if (file.exists(f_cache)) {
    res <- readRDS(f_cache)
  } else {
    res <- parse_result(ol_events$url[i])
    if (!is.null(res)) saveRDS(res, f_cache)
  }
  if (!is.null(res) && nrow(res) > 0) {
    results[[i]] <- bind_cols(ol_events[rep(i, nrow(res)), c("Games", "discipline", "url", "title")], res)
  }
  if (i %% 10 == 0) cat("Parsed", i, "of", n, "event pages\n")
}
ol <- bind_rows(results) %>% mutate(norm_name = norm(athlete_name))
write_csv(ol, f_parsed)
cat("Olympedia rows parsed:", nrow(ol), "| with a medal:", sum(!is.na(ol$Medal)), "\n")
cat("Events with no athletes parsed (page layout not recognised):",
    sum(!ol_events$url %in% ol$url), "\n")
if (any(!ol_events$url %in% ol$url)) {
  print(as.data.frame(ol_events[!ol_events$url %in% ol$url, c("Games", "discipline", "title", "url")]))
}

# ---- 3. Match Olympedia events to the package's event names -------------------------------
# Package event = discipline + " " + Olympedia event title, e.g.
# "Rowing Eights, Men" = "Rowing" + "Eights, Men".
ext <- read_csv(f_ext, show_col_types = FALSE, na = "NA")
pkg_events <- distinct(ext, Games, Event)

match_one <- function(g, e) {
  cand <- ol_events %>%
    filter(Games == g, endsWith(e, title), nchar(e) > nchar(title))
  if (nrow(cand) == 0) return(NA_character_)
  prefix <- str_squish(substr(e, 1, nchar(e) - nchar(cand$title)))
  ok <- norm(prefix) == norm(cand$discipline)
  if (any(ok)) return(cand$url[ok][1])
  if (n_distinct(cand$url) == 1) return(cand$url[1])
  cand$url[which.max(nchar(cand$title))]
}
pkg_events$url <- map2_chr(pkg_events$Games, pkg_events$Event, match_one)
# Manual aliases for events named differently in the package and in Olympedia
# (found by running the script and reading the "Unmatched package events" list)
aliases <- tribble(
  ~Event,                                       ~discipline,           ~title,
  "Artistic Gymnastics Team All-Around, Men",   "Artistic Gymnastics", "Team, Men",
  "Athletics 3,000 metres Steeplechase, Women", "Athletics",           "Steeplechase (3,000 metres), Women"
)
for (k in seq_len(nrow(aliases))) {
  for (j in which(is.na(pkg_events$url) & pkg_events$Event == aliases$Event[k])) {
    hit <- ol_events %>%
      filter(Games == pkg_events$Games[j], discipline == aliases$discipline[k],
             title == aliases$title[k])
    if (nrow(hit) == 1) pkg_events$url[j] <- hit$url
  }
}
cat("\nPackage events matched to an Olympedia event:",
    sum(!is.na(pkg_events$url)), "of", nrow(pkg_events), "\n")
if (any(is.na(pkg_events$url))) {
  cat("Unmatched package events (first 15):\n")
  print(head(pkg_events$Event[is.na(pkg_events$url)], 15))
}

# ---- 4. Fill NOC and Medal ------------------------------------------------------------------
ol_key <- ol %>%
  group_by(Games, url, norm_name) %>%
  summarise(ol_noc = first(na.omit(NOC)), ol_medal = first(na.omit(Medal)), .groups = "drop")

fixed <- ext %>%
  left_join(pkg_events, by = c("Games", "Event")) %>%
  mutate(norm_name = norm(Name)) %>%
  left_join(ol_key, by = c("Games", "url", "norm_name"))

cat("\nPackage rows found on Olympedia:", sum(!is.na(fixed$ol_noc) | !is.na(fixed$ol_medal)),
    "of", nrow(fixed), "\n")
cat("Rows with missing NOC before:", sum(is.na(fixed$NOC)), "\n")
cat("Medal rows before:", sum(!is.na(fixed$Medal)), "\n")

fixed <- fixed %>%
  mutate(NOC   = coalesce(NOC, ol_noc),
         Medal = coalesce(ol_medal, Medal)) %>%
  left_join(select(read_csv(f_noc, show_col_types = FALSE, na = character()), NOC, region),
            by = "NOC") %>%
  mutate(Team = coalesce(Team, region))

cat("Rows with missing NOC after:", sum(is.na(fixed$NOC)), "\n")
cat("Medal rows after:", sum(!is.na(fixed$Medal)), "\n")

out <- fixed %>%
  select(ID, Name, Sex, Age, Height, Weight, Team, NOC, Games, Year, Season,
         City, Sport, Event, Medal) %>%
  distinct()
write_csv(out, f_fixed, na = "NA")
cat("\nSaved:", f_fixed, "\n")

# ---- 5. Check against the official medal table -----------------------------------------------------
data("medal_table", package = "olympicAthletes", envir = environment())
mine <- out %>%
  filter(!is.na(Medal), !is.na(NOC)) %>%
  distinct(Games, NOC, Event, Medal) %>%
  count(Games, NOC, name = "medals_here")
cmp <- full_join(mine, select(medal_table, Games = games, NOC = noc, total),
                 by = c("Games", "NOC")) %>%
  filter(Games %in% editions$Games) %>%
  mutate(medals_here = replace_na(medals_here, 0L),
         total       = replace_na(total, 0L),
         diff        = medals_here - total)
cat("\nNOCs where unique medals still differ from medal_table:", sum(cmp$diff != 0), "\n")
print(as.data.frame(arrange(filter(cmp, diff != 0), diff)), row.names = FALSE)
cat("Total medals here:", sum(cmp$medals_here), "| medal_table:", sum(cmp$total), "\n")
for (g in editions$Games) {
  cat(g, "- USA:", cmp$medals_here[cmp$Games == g & cmp$NOC == "USA"],
      "(medal_table:", cmp$total[cmp$Games == g & cmp$NOC == "USA"], ")\n")
}
