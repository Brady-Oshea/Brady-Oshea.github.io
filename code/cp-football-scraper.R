library(httr)
library(rvest)
library(dplyr)
library(stringr)
library(tidyr)
library(readxl)
library(purrr)

# =====================================================================
# STAGE 1: Scrape Cal Poly football box scores (gopoly.com) for every
# game played so far in 2026, pull out Cal Poly's individual Passing /
# Rushing / Receiving / Defensive / Kicking / Punting tables, and build
# one WIDE game log: one row per player, per game, with every stat as
# its own column.
#
# Each box score page has a table for BOTH teams in every category
# (same column headers), so instead of parsing HTML structure to tell
# the teams apart, we scrape every table that matches a category's
# column signature and then keep only the rows whose player name
# matches someone on the Cal Poly roster -- the opponent's players
# simply won't match, so this cleanly isolates Cal Poly's rows.
# =====================================================================

ROSTER_XLSX <- "~/Downloads/CP Roster (3).xlsx"
OUTPUT_CSV  <- "~/Cal Poly Football/cal_poly_game_log.csv"

roster <- read_excel(ROSTER_XLSX, col_types = "text") %>%
  rename(jersey = `Jersey #`, name = Name, position = Positon) %>%
  filter(!is.na(name)) %>%
  mutate(position = str_trim(position))

normalize_name <- function(x) {
  x <- tolower(x)
  flipped <- ifelse(str_detect(x, ","),
                    str_trim(paste(str_trim(str_split_fixed(x, ",", 2)[, 2]),
                                   str_trim(str_split_fixed(x, ",", 2)[, 1]))),
                    x)
  # drop suffixes like "jr", "ii", "iii" so box-score "Grigsby Jr., Anthony"
  # matches roster "Anthony Grigsby" / "Anthony Grigsby Jr."
  flipped <- str_remove_all(flipped, "\\b(jr|sr|ii|iii|iv)\\b")
  str_squish(str_remove_all(flipped, "[^a-z ]"))
}

roster <- roster %>% mutate(name_key = normalize_name(name))

# Games played so far this season. Box score IDs run sequentially --
# add a new row each week once that game has a box score posted.
games <- tribble(
  ~week, ~date,        ~opponent,              ~url,
  1,     "2026-08-28", "Idaho",                "https://gopoly.com/sports/football/stats/2026/idaho/boxscore/9626",
  2,     "2026-09-05", "Central Washington",   "https://gopoly.com/sports/football/stats/2026/central-washington/boxscore/9627",
  3,     "2026-09-12", "at San Jose State",    "https://gopoly.com/sports/football/stats/2026/san-jose-state/boxscore/9628",
  4,     "2026-09-19", "San Diego",            "https://gopoly.com/sports/football/stats/2026/san-diego/boxscore/9629",
  5,     "2026-09-26", "at Eastern Washington","https://gopoly.com/sports/football/stats/2026/eastern-washington/boxscore/9630",
  6,     "2026-10-03", "Weber State",          "https://gopoly.com/sports/football/stats/2026/weber-state/boxscore/9631",
  7,     "2026-10-10", "at Idaho State",       "https://gopoly.com/sports/football/stats/2026/no-16-idaho-state/boxscore/9632",
  8,     "2026-10-17", "at Northern Colorado", "https://gopoly.com/sports/football/stats/2026/northern-colorado/boxscore/9633"
)

# Each entry: the required column (to identify the table) and which
# columns to keep, renamed to tidy snake_case.
#
# NOTE on "long": passing, rushing, and receiving all have a long-play
# column. In the wide output every stat needs a unique column name, so
# they're named pass_long / rush_long / rec_long.
#
# NOTE on punting: the real punting table's average column is "Avg"
# (no period) -- NOT "Avg." like rushing's. "Punts." is unique to the
# punting table, so that's used as the signature instead.
#
# NOTE on field goals: there's no per-player "FG made" summary table at
# all. The real "Field Goals" table is a per-ATTEMPT log (one row per
# kick: Player | Qtr. | Clock. | Yds | Result, Result is "GOOD"/
# "MISSED"), so it's handled separately below.
category_signatures <- list(
  passing = list(sig = "Cmp",  cols = c(player="Player", cmp="Cmp", att="Att", pass_yds="Yds.",
                                        pass_td="TD", int="INT", pass_long="Long")),
  rushing = list(sig = "Net",  cols = c(player="Player", rush_att="Att", rush_net="Net",
                                        rush_td="TD", rush_long="Lg")),
  receiving = list(sig = "Rec.", cols = c(player="Player", rec="Rec.", rec_yds="Yds.",
                                          rec_td="TD", rec_long="Long")),
  defensive = list(sig = "Solo", cols = c(player="Player", solo="Solo", ast="Ast", tot="Tot",
                                          int_def="INT", brup="BrUp")),
  punting = list(sig = "Punts.", cols = c(player="Player", punts="Punts.", punt_yds="Yds.",
                                          punt_avg="Avg", punt_long="Long"))
)

# Field goals get their own signature (identified by the unique "Clock."
# column) and are aggregated separately, since they're per-attempt rows
# rather than a per-player summary.
fieldgoal_signature <- "Clock."

get_table_by_signature <- function(page, required_col) {
  tables <- page %>% html_elements("table")
  out <- list()
  for (t in tables) {
    tbl <- tryCatch(t %>% html_table(fill = TRUE), error = function(e) NULL)
    if (!is.null(tbl) && required_col %in% names(tbl)) out[[length(out) + 1]] <- tbl
  }
  out
}

scrape_box_score <- function(url, week, date, opponent) {
  resp <- tryCatch(
    GET(url, add_headers(`User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64)"), timeout(20)),
    error = function(e) e
  )
  if (inherits(resp, "error") || status_code(resp) != 200) {
    cat("  FAILED to fetch box score:", url, "\n")
    return(list())
  }
  page <- read_html(resp)
  
  results <- list()
  for (cat_name in names(category_signatures)) {
    spec <- category_signatures[[cat_name]]
    candidate_tables <- get_table_by_signature(page, spec$sig)
    if (length(candidate_tables) == 0) next
    
    rows <- map_dfr(candidate_tables, function(tbl) {
      keep_cols <- intersect(spec$cols, names(tbl))
      if (!"Player" %in% keep_cols) return(tibble())
      sub <- tbl[, keep_cols, drop = FALSE]
      names(sub) <- names(spec$cols)[match(keep_cols, spec$cols)]
      
      # the defensive table's "sack" and "tackles-for-loss" columns have
      # inconsistent punctuation across box scores (e.g. "Sack/Yds" vs
      # "Sack-Yds"), so find them by pattern instead of an exact name
      if (cat_name == "defensive") {
        sack_col <- names(tbl)[str_detect(tolower(names(tbl)), "sack")][1]
        tfl_col  <- names(tbl)[str_detect(tolower(names(tbl)), "tfl")][1]
        if (!is.na(sack_col)) sub$sack <- tbl[[sack_col]]
        if (!is.na(tfl_col))  sub$tfl  <- tbl[[tfl_col]]
      }
      sub
    })
    if (nrow(rows) == 0) next
    
    rows <- rows %>%
      mutate(name_key = normalize_name(player)) %>%
      inner_join(roster %>% select(name_key, name, position, jersey), by = "name_key") %>%
      mutate(week = week, date = date, opponent = opponent)
    
    results[[cat_name]] <- rows
  }
  
  # --- Field goals: per-attempt log -> aggregate to makes/attempts ---
  fg_tables <- get_table_by_signature(page, fieldgoal_signature)
  if (length(fg_tables) > 0) {
    fg_rows <- map_dfr(fg_tables, function(tbl) {
      if (!all(c("Player", "Result") %in% names(tbl))) return(tibble())
      tibble(player = tbl[["Player"]], result = tbl[["Result"]])
    })
    if (nrow(fg_rows) > 0) {
      fg_summary <- fg_rows %>%
        mutate(name_key = normalize_name(player)) %>%
        inner_join(roster %>% select(name_key, name, position, jersey), by = "name_key") %>%
        group_by(name_key, name, position, jersey) %>%
        summarise(fgm = sum(str_detect(toupper(result), "GOOD")),
                  fga = n(), .groups = "drop") %>%
        mutate(week = week, date = date, opponent = opponent)
      if (nrow(fg_summary) > 0) results[["fieldgoals"]] <- fg_summary
    }
  }
  
  results
}

cat("Scraping", nrow(games), "box scores from gopoly.com...\n")
all_results <- list()
for (i in seq_len(nrow(games))) {
  g <- games[i, ]
  cat("Week", g$week, "-", g$opponent, "\n")
  res <- scrape_box_score(g$url, g$week, g$date, g$opponent)
  all_results[[length(all_results) + 1]] <- res
  Sys.sleep(1.5)
}

# Flatten: one data frame per category, across all weeks
# (fieldgoals isn't in category_signatures -- it's built separately in
# scrape_box_score -- so it's added here explicitly)
all_category_names <- c(names(category_signatures), "fieldgoals")
by_category <- list()
for (cat_name in all_category_names) {
  cat_tables <- map(all_results, ~ .x[[cat_name]]) %>% compact()
  if (length(cat_tables) == 0) next
  by_category[[cat_name]] <- bind_rows(cat_tables)
}

# ---------------------------------------------------------------------
# Build the WIDE game log: one row per player per week, every stat in
# its own column. Each category becomes a player-week table with its
# own stat columns, then they're all full-joined together on the
# player/game identifiers. A stat a player didn't record that week
# (e.g. a WR's passing stats) is left blank (NA).
# ---------------------------------------------------------------------
id_cols <- c("name", "position", "jersey", "week", "date", "opponent")

# Column order for the final CSV
stat_order <- c("cmp","att","pass_yds","pass_td","int","pass_long",
                "rush_att","rush_net","rush_td","rush_long",
                "rec","rec_yds","rec_td","rec_long",
                "solo","ast","tot","sack","tfl","int_def","brup",
                "punts","punt_yds","punt_avg","punt_long",
                "fgm","fga")

category_wide <- map(names(by_category), function(cat_name) {
  df <- by_category[[cat_name]]
  stat_cols <- intersect(stat_order, names(df))
  df %>%
    mutate(across(all_of(stat_cols),
                  ~ suppressWarnings(as.numeric(str_extract(as.character(.), "-?[0-9.]+"))))) %>%
    select(all_of(id_cols), all_of(stat_cols)) %>%
    # guard against the same player showing up twice in one category in
    # one game (e.g. a duplicated table on the page) so the join below
    # can't create duplicate rows
    distinct(across(all_of(id_cols)), .keep_all = TRUE)
})

game_log <- reduce(category_wide, full_join, by = id_cols) %>%
  select(all_of(id_cols), any_of(stat_order)) %>%
  arrange(week, position, name)

write.csv(game_log, OUTPUT_CSV, row.names = FALSE, na = "")
cat("\nSaved", nrow(game_log), "player-game rows (", n_distinct(game_log$name), "players,",
    n_distinct(game_log$week), "weeks) to", OUTPUT_CSV, "\n")

# Players on the roster who never showed up in any box score this
# season (didn't play, or -- more likely for OL/IOL/LS -- the position
# just isn't tracked in individual box score tables)
no_stats <- setdiff(roster$name, game_log$name)
if (length(no_stats) > 0) {
  cat("\nNo individual stats found this season for:\n -",
      paste(no_stats, collapse = ", "), "\n")
}