# =============================================================================
# 01_prepare_data.R
# Liest alle Rohdaten ein und baut EINEN monatlichen Datensatz für EDA,
# Modellierung und Shiny-App.
#
# Verwendung:
#   source("R/01_prepare_data.R")    # stellt prepare_data() bereit
#   df <- prepare_data()             # tibble, eine Zeile pro Monat
#   Rscript R/01_prepare_data.R      # schreibt data/monthly.csv
#
# Pfade sind relativ zum Repo-Root (dort muss das Working Directory liegen).
# =============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(readxl)
})

# ---- Parameter --------------------------------------------------------------

PERIOD_START <- as.Date("2005-01-01")   # EU Weekly Oil Bulletin beginnt 2005
WAR_START    <- as.Date("2022-03-01")   # erster voller Monat nach dem 24.02.2022
INDEX_BASE   <- 2019                    # Index = 100 im Jahresmittel 2019 (Vorkriegsbasis)
NORM_YEARS   <- 1991:2020               # Klimanormperiode für Heizgradtage

FUELS <- c("benzin", "diesel", "heizoel")

# Excel-Datum: kann als Date, Zahl (Excel-Seriennummer) oder Text ankommen
parse_excel_date <- function(x) {
  if (inherits(x, c("POSIXt", "Date"))) return(as.Date(x))
  num <- suppressWarnings(as.numeric(x))
  out <- as.Date(num, origin = "1899-12-30")
  txt <- is.na(out) & !is.na(x)
  out[txt] <- suppressWarnings(dmy(as.character(x[txt])))
  out
}

to_num <- function(x) as.numeric(str_remove_all(as.character(x), "'"))

# ---- 1. Schweiz: LIK-Durchschnittspreise (BFS) --------------------------------
# Spalten: Monat | Bleifrei 95 (CHF/l) | Diesel (CHF/l) | Heizöl 3'001-6'000 l (CHF/100 l)
read_ch <- function(path = "Landesindex CHF Benzin95 und Diesel.xlsx") {
  read_excel(path) %>%
    select(raw_date = 1, ch_benzin = 2, ch_diesel = 3, ch_heizoel_100l = 4) %>%
    mutate(date = floor_date(parse_excel_date(raw_date), "month")) %>%
    filter(!is.na(date)) %>%
    mutate(across(c(ch_benzin, ch_diesel, ch_heizoel_100l), to_num),
           ch_heizoel = ch_heizoel_100l / 100) %>%
    select(date, ch_benzin, ch_diesel, ch_heizoel)
}

# ---- 2. EU: Weekly Oil Bulletin (EUR/1000 l, wöchentlich -> Monatsmittel) ----
read_eu <- function(path = "Weekly Oil Bulletin Euro Benzin95 und Diesel.xlsx") {
  read_excel(path) %>%
    select(raw_date = 1, eu_benzin = 2, eu_diesel = 3, eu_heizoel = 4) %>%
    mutate(date = floor_date(parse_excel_date(raw_date), "month")) %>%
    filter(!is.na(date)) %>%
    mutate(across(starts_with("eu_"), ~ to_num(.x) / 1000)) %>%   # -> EUR/l
    group_by(date) %>%
    summarise(n_weeks = n(),
              across(starts_with("eu_"), ~ mean(.x, na.rm = TRUE)),
              .groups = "drop") %>%
    mutate(across(starts_with("eu_"), ~ if_else(is.nan(.x), NA_real_, .x)))
}

# ---- 3. Wechselkurs EUR/CHF (SNB, Monatsmittel, CHF pro 1 EUR) ---------------
read_fx <- function(path = "Euro Exchange.xlsx") {
  read_excel(path, col_types = "text") %>%
    select(month = 1, eur_chf = 2) %>%
    mutate(date = ymd(paste0(month, "-01"), quiet = TRUE),
           eur_chf = as.numeric(eur_chf)) %>%
    filter(!is.na(date), !is.na(eur_chf)) %>%
    select(date, eur_chf)
}

# ---- 4. Heizgradtage (BFE) -----------------------------------------------------
# Neben dem Rohwert:
#   hgt_norm     = Mittel desselben Kalendermonats 1991-2020
#   hgt_anom     = Abweichung vom Normwert (positiv = kälter als normal)
#   season       = Heizsaison Okt-Apr, z.B. "2021/22" (Mai-Sep = NA)
#   winter_type  = kalt / normal / warm: Saisonsumme HGT im Vergleich zu den
#                  Terzilen der Saisonsummen im Analysezeitraum. (Gegenüber
#                  1991-2020 wären wegen der Erwärmung fast alle Winter seit
#                  2013 "warm" -> keine Unterscheidung innerhalb unserer Daten.)
read_hgt <- function(path = "Heizgradtage und Kühlgradtage.csv") {
  hgt <- read_csv(path, show_col_types = FALSE) %>%
    transmute(date = make_date(Jahr, Monat, 1), hgt = as.numeric(HGT)) %>%
    filter(!is.na(date), !is.na(hgt))

  norm <- hgt %>%
    filter(year(date) %in% NORM_YEARS) %>%
    group_by(m = month(date)) %>%
    summarise(hgt_norm = mean(hgt), .groups = "drop")

  hgt <- hgt %>%
    mutate(m = month(date)) %>%
    left_join(norm, by = "m") %>%
    mutate(hgt_anom = hgt - hgt_norm,
           season_start = case_when(m >= 10 ~ year(date),
                                    m <= 4  ~ year(date) - 1L,
                                    TRUE    ~ NA_integer_),
           season = if_else(is.na(season_start), NA_character_,
                            sprintf("%d/%02d", season_start, (season_start + 1) %% 100)))

  seasons <- hgt %>%
    filter(!is.na(season)) %>%
    group_by(season, season_start) %>%
    summarise(season_hgt = sum(hgt), n_months = n(), .groups = "drop") %>%
    filter(n_months == 7)                    # nur vollständige Saisons

  cuts <- seasons %>%
    filter(season_start >= year(PERIOD_START)) %>%
    pull(season_hgt) %>%
    quantile(c(1/3, 2/3))

  seasons <- seasons %>%
    mutate(winter_type = case_when(season_hgt >= cuts[2] ~ "kalt",
                                   season_hgt <= cuts[1] ~ "warm",
                                   TRUE                  ~ "normal"),
           winter_type = factor(winter_type, levels = c("warm", "normal", "kalt")))

  hgt %>%
    left_join(select(seasons, season, season_hgt, winter_type), by = "season") %>%
    select(date, hgt, hgt_norm, hgt_anom, season, season_hgt, winter_type)
}

# ---- 5. Zusammenführen + abgeleitete Variablen --------------------------------
prepare_data <- function() {
  ch  <- read_ch()
  eu  <- read_eu()
  fx  <- read_fx()
  hgt <- read_hgt()

  end_date <- min(max(ch$date), max(eu$date), max(fx$date), max(hgt$date))

  df <- ch %>%
    inner_join(eu,  by = "date") %>%
    inner_join(fx,  by = "date") %>%
    left_join(hgt,  by = "date") %>%
    filter(date >= PERIOD_START, date <= end_date) %>%
    arrange(date) %>%
    mutate(year  = year(date),
           month = month(date),
           war   = as.integer(date >= WAR_START),
           period = factor(if_else(war == 1, "Krieg (ab 03/2022)", "Vorkrieg"),
                           levels = c("Vorkrieg", "Krieg (ab 03/2022)")))

  for (f in FUELS) {
    ch_col <- paste0("ch_", f); eu_col <- paste0("eu_", f)
    df <- df %>%
      mutate(
        # EU-Preis in CHF umgerechnet
        "eu_{f}_chf" := .data[[eu_col]] * eur_chf,
        # Preisdifferenz CH - EU (beide in CHF/l)
        "gap_{f}"    := .data[[ch_col]] - .data[[eu_col]] * eur_chf,
        # Index 2019 = 100 (macht unterschiedlich besteuerte Reihen vergleichbar)
        "idx_ch_{f}" := 100 * .data[[ch_col]] / mean(.data[[ch_col]][year == INDEX_BASE], na.rm = TRUE),
        "idx_eu_{f}" := 100 * (.data[[eu_col]] * eur_chf) /
                         mean((.data[[eu_col]] * eur_chf)[year == INDEX_BASE], na.rm = TRUE),
        # monatliche Veränderung in % (Log-Differenz * 100)
        "d_ch_{f}"   := 100 * (log(.data[[ch_col]]) - log(lag(.data[[ch_col]]))),
        "d_eu_{f}"   := 100 * (log(.data[[eu_col]] * eur_chf) - log(lag(.data[[eu_col]] * eur_chf)))
      )
  }

  df %>%
    mutate(d_eur_chf = 100 * (log(eur_chf) - log(lag(eur_chf)))) %>%
    relocate(date, year, month, war, period)
}

# ---- Als Skript ausgeführt: CSV schreiben + kurzer Check --------------------
if (sys.nframe() == 0) {
  df <- prepare_data()
  dir.create("data", showWarnings = FALSE)
  write_csv(df, "data/monthly.csv")

  cat(sprintf("data/monthly.csv: %d Monate (%s bis %s), %d Spalten\n",
              nrow(df), format(min(df$date), "%Y-%m"), format(max(df$date), "%Y-%m"), ncol(df)))
  cat("\nFehlende Werte pro Spalte (nur > 0):\n")
  na <- colSums(is.na(df)); print(na[na > 0])
  cat("\nWinter-Klassifikation (Heizsaisons im Zeitraum):\n")
  df %>% distinct(season, season_hgt, winter_type) %>% filter(!is.na(season)) %>%
    print(n = Inf)
}
