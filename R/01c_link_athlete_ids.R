# =============================================================================
# 01c_link_athlete_ids.R: repairs the athlete IDs of the 2018-2024 extension
#
# Problem: in the extension (R/01_build_extended_data.R) an athlete keeps the
# Kaggle ID only when the name is identical in both sources. Many returning
# athletes are spelled differently (accents lost in Kaggle, middle names,
# parenthetical alternates), so they get a NEW ID and look like new athletes
# in 2018-2024. Careers then seem to end in 2016 and restart in 2020:
# only 14% of the Summer 2016 athletes appear in 2020, against about 33-35%
# between any other two consecutive Summer Games.
# The reverse also happens: two different people with the same name share an ID
# (e.g. a 1964 athlete and a 2020 athlete), which creates careers of 100 years.
#
# What this script does
#   1. Splits false links: an ID that appears before 2017 and after 2017 with
#      birth years (Year - Age) more than 3 years apart is two different people.
#   2. Links athletes of the extension that have a new ID to Kaggle athletes
#      who do not appear in the extension, when
#        - same sex, same NOC, birth year within 1.5 years,
#        - names share at least one word and every word of the shorter name
#          is found in the longer one (exactly, or with a similarity >= 0.8
#          for words of 4+ letters, which absorbs the lost accents), and
#          both names have at least two words,
#        - the match is one-to-one (ambiguous pairs are left unlinked).
#
# Input : data/raw/athlete_events.csv, athlete_events_2018_2024[_fixed].csv
# Output: data/raw/athlete_events_2018_2024_linked.csv   (R/02_make_tables.R uses it)
#         data/processed/athlete_id_links.csv             (audit: every link made)
# Run from the project root, after R/01_build_extended_data.R (and 01b).
# =============================================================================
source(file.path("R", "00_setup.R"))

if (!requireNamespace("stringi", quietly = TRUE)) install.packages("stringi")

ev <- read_csv(f_events, show_col_types = FALSE)
f_ext_fixed <- file.path(path_raw, "athlete_events_2018_2024_fixed.csv")
f_ext <- if (file.exists(f_ext_fixed)) f_ext_fixed else file.path(path_raw, "athlete_events_2018_2024.csv")
ext <- read_csv(f_ext, show_col_types = FALSE)
stopifnot(identical(names(ext), names(ev)))
cat("Kaggle rows:", nrow(ev), "| extension rows:", nrow(ext), "(", basename(f_ext), ")\n")

ext_original <- ext   # kept for the before/after comparison

# ---- helpers ---------------------------------------------------------------------
norm_name <- function(x) {
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  x <- tolower(x)
  x <- gsub("\\([^)]*\\)", " ", x)      # drop parenthetical alternates
  x <- gsub("[^a-z ]", " ", x)
  trimws(gsub(" +", " ", x))
}

athlete_summary <- function(d) {
  d %>%
    mutate(birth = Year - Age) %>%
    group_by(ID) %>%
    summarise(Name = first(Name), Sex = first(Sex), NOC = first(NOC),
              birth = suppressWarnings(median(birth, na.rm = TRUE)),
              .groups = "drop") %>%
    mutate(birth = ifelse(is.finite(birth), birth, NA_real_),
           nm = norm_name(Name))
}

# share of the athletes of one Games who also compete at the next one
return_share <- function(d, season, y0, y1) {
  a <- unique(d$ID[d$Season == season & d$Year == y0])
  b <- unique(d$ID[d$Season == season & d$Year == y1])
  mean(a %in% b)
}

# ---- 1. Split false links (same name, different person) ------------------------------
shared <- intersect(ev$ID, ext$ID)
birth_old <- ev  %>% filter(ID %in% shared) %>% group_by(ID) %>%
  summarise(birth_old = suppressWarnings(median(Year - Age, na.rm = TRUE)), .groups = "drop")
birth_new <- ext %>% filter(ID %in% shared) %>% group_by(ID) %>%
  summarise(birth_new = suppressWarnings(median(Year - Age, na.rm = TRUE)), .groups = "drop")
false_links <- inner_join(birth_old, birth_new, by = "ID") %>%
  filter(is.finite(birth_old), is.finite(birth_new), abs(birth_old - birth_new) > 3)

cat("\nIDs shared by Kaggle and the extension:", length(shared),
    "| false links (birth years more than 3 apart):", nrow(false_links), "\n")

if (nrow(false_links) > 0) {
  fresh_ids <- max(c(ev$ID, ext$ID)) + seq_len(nrow(false_links))
  swap <- setNames(fresh_ids, as.character(false_links$ID))
  hit <- as.character(ext$ID) %in% names(swap)
  ext$ID[hit] <- as.integer(unname(swap[as.character(ext$ID[hit])]))
}

# ---- 2. Link returning athletes that got a new ID ------------------------------------------
old_a <- athlete_summary(ev)  %>% filter(!ID %in% ext$ID, !is.na(birth))   # Kaggle athletes not seen after 2016
new_a <- athlete_summary(ext) %>% filter(!ID %in% ev$ID,  !is.na(birth))   # extension athletes with a new ID
cat("Kaggle athletes not in the extension:", nrow(old_a),
    "| extension athletes with a new ID:", nrow(new_a), "\n")

tokens <- function(a) {
  a %>%
    select(ID, Sex, NOC, nm) %>%
    mutate(token = strsplit(nm, " ", fixed = TRUE)) %>%
    tidyr::unnest(token) %>%
    filter(nchar(token) >= 2) %>%
    distinct(ID, Sex, NOC, token)
}

# candidate pairs: same sex, same NOC and at least one word in common
pairs <- suppressWarnings(
  inner_join(tokens(new_a), tokens(old_a), by = c("token", "Sex", "NOC"),
             suffix = c("_n", "_o"))
) %>% distinct(ID_n, ID_o)

cand <- pairs %>%
  left_join(transmute(new_a, ID_n = ID, Name_n = Name, NOC, Sex, birth_n = birth, nm_n = nm), by = "ID_n") %>%
  left_join(transmute(old_a, ID_o = ID, Name_o = Name, birth_o = birth, nm_o = nm), by = "ID_o") %>%
  filter(abs(birth_n - birth_o) <= 1.5)
cat("Candidate pairs (sex, NOC, birth year, one common word):", nrow(cand), "\n")

# every word of the shorter name must be found in the longer one
name_score <- function(a, b) {
  ta <- strsplit(a, " ", fixed = TRUE)[[1]]
  tb <- strsplit(b, " ", fixed = TRUE)[[1]]
  if (length(ta) <= length(tb)) { s <- ta; l <- tb } else { s <- tb; l <- ta }
  if (length(s) < 2) return(0)
  found <- vapply(s, function(t) {
    if (t %in% l) return(TRUE)
    ok <- nchar(l) >= 4 & nchar(t) >= 4
    if (!any(ok)) return(FALSE)
    d <- as.vector(adist(t, l[ok]))
    any(1 - d / pmax(nchar(t), nchar(l[ok])) >= 0.8)
  }, logical(1))
  mean(found)
}
cand$score <- mapply(name_score, cand$nm_n, cand$nm_o, USE.NAMES = FALSE)

accepted <- cand %>%
  filter(score >= 0.99) %>%
  group_by(ID_n) %>% mutate(n_old = n_distinct(ID_o)) %>% ungroup() %>%
  group_by(ID_o) %>% mutate(n_new = n_distinct(ID_n)) %>% ungroup()

links <- filter(accepted, n_old == 1, n_new == 1)
cat("Pairs accepted:", nrow(accepted), "| one-to-one links used:", nrow(links),
    "| ambiguous pairs left unlinked:", nrow(accepted) - nrow(links), "\n")

id_map <- setNames(links$ID_o, as.character(links$ID_n))
hit <- as.character(ext$ID) %in% names(id_map)
ext$ID[hit] <- as.integer(unname(id_map[as.character(ext$ID[hit])]))

write_csv(select(links, ID_new = ID_n, ID_old = ID_o, Name_new = Name_n, Name_old = Name_o, NOC, birth_n, birth_o),
          file.path(path_processed, "athlete_id_links.csv"))

# ---- 3. Save and check -------------------------------------------------------------------------
f_out <- file.path(path_raw, "athlete_events_2018_2024_linked.csv")
write_csv(ext, f_out, na = "NA")
cat("\nSaved:", f_out, "\n")
cat("Rows unchanged:", nrow(ext) == nrow(ext_original), "\n")

before <- bind_rows(ev, ext_original)
after  <- bind_rows(ev, ext)
cat("Distinct athletes before:", n_distinct(before$ID), "| after:", n_distinct(after$ID), "\n")

cat("\n=== Share of athletes who return to the next Games ===\n")
checks <- tibble::tribble(
  ~season,  ~from, ~to,
  "Summer", 2008,  2012,
  "Summer", 2012,  2016,
  "Summer", 2016,  2020,
  "Summer", 2020,  2024,
  "Winter", 2010,  2014,
  "Winter", 2014,  2018,
  "Winter", 2018,  2022)
checks$before <- mapply(function(s, a, b) return_share(before, s, a, b), checks$season, checks$from, checks$to)
checks$after  <- mapply(function(s, a, b) return_share(after,  s, a, b), checks$season, checks$from, checks$to)
print(as.data.frame(mutate(checks, across(c(before, after), ~ round(.x, 3)))))
cat("Expected: about 0.33-0.35 for Summer. The 2016 -> 2020 value rises a lot but may stay",
    "a little lower: the Tokyo Games were postponed.\n")
