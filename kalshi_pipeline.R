# kalshi_pipeline.R
# Kalshi 2026 midterms x data centers: daily and weekly (Sun-Sat) panels, Jan 1 - Nov 3, 2026.
#
# What it pulls (public endpoints, no API key):
#   * every 2026 U.S. Senate general-election race (35 races incl. the OH and FL specials)
#   * the 2026 chamber-control markets: who wins the Senate, who wins the House
#   * every data-center market on Kalshi (any series whose title mentions "data center")
#     that was open at some point between Jan 1 and Nov 3, 2026 and has traded
#
# What it writes (next to this script):
#   kalshi_markets.csv        one row per contract: topic, state, party, dates, result, rules
#   kalshi_daily.csv          one row per contract per day (ET calendar day)
#   kalshi_weekly.csv         one row per contract per Sun-Sat week
#   kalshi_senate_daily.csv   one row per Senate race (or Senate control) per day
#   kalshi_senate_weekly.csv  one row per Senate race (or Senate control) per Sun-Sat week
#   kalshi_control_daily.csv  one row per chamber (Senate, House) per day: P(Dem), P(Rep)
#   kalshi_control_weekly.csv one row per chamber per Sun-Sat week
#   kalshi_raw_download.rds   the raw API responses, for audit
#
# Probability used everywhere (p_yes):
#   midpoint of the closing bid and ask when the spread is 10 cents or less ("mid");
#   otherwise the day's last trade price if the contract traded ("trade");
#   otherwise missing ("none"). A bid of 0 and an ask of 1 is an empty book, not 50%.
#
# Kalshi's daily candles close at midnight ET, so each row is an ET calendar day.
# Election Day (Nov 3) includes results-night trading; the *_pre_eday columns drop it.

suppressPackageStartupMessages({
  library(httr2)
  library(dplyr)
  library(purrr)
  library(readr)
  library(tibble)
  library(lubridate)
  library(tidyr)
})

base_url     <- "https://external-api.kalshi.com/trade-api/v2"
window_start <- as.Date("2026-01-01")
window_end   <- as.Date("2026-11-03")   # Election Day, inclusive
max_spread   <- 0.10

# Candles are requested a little past each end and then trimmed to ET dates.
start_ts <- as.integer(as.POSIXct("2026-01-01 06:00:00", tz = "UTC"))
end_ts   <- as.integer(as.POSIXct("2026-11-04 06:00:00", tz = "UTC"))

# ---------------------------------------------------------------------------
# API helpers
# ---------------------------------------------------------------------------
kalshi_get <- function(path, query = list()) {
  resp <- request(paste0(base_url, path)) |>
    req_url_query(!!!query) |>
    req_timeout(60) |>
    req_retry(max_tries = 6) |>              # retries 429 / 503 with backoff
    req_throttle(rate = 10) |>               # well under the public read limit
    req_error(is_error = \(r) FALSE) |>      # handle 404s ourselves
    req_perform()
  if (resp_status(resp) >= 400) return(NULL)
  resp_body_json(resp, simplifyVector = FALSE)
}

get_all <- function(path, query, key) {
  out <- list(); cursor <- ""
  repeat {
    q <- c(query, list(limit = 1000))
    if (nzchar(cursor)) q$cursor <- cursor
    r <- kalshi_get(path, q)
    if (is.null(r)) break
    out <- c(out, r[[key]])
    cursor <- r$cursor
    if (is.null(cursor) || !nzchar(cursor)) break
  }
  out
}

chr <- function(x, name) {
  v <- x[[name]]
  if (is.null(v) || length(v) == 0) NA_character_ else as.character(v)
}

# Live endpoints use *_dollars / *_fp field names; historical endpoints drop the suffix.
num <- function(x, name) {
  if (is.null(x)) return(NA_real_)
  for (k in c(paste0(name, "_dollars"), paste0(name, "_fp"), name)) {
    v <- x[[k]]
    if (!is.null(v) && length(v) > 0) return(as.numeric(v))
  }
  NA_real_
}

market_row <- function(x, endpoint) tibble(
  series_ticker = NA_character_,
  event_ticker  = chr(x, "event_ticker"),
  market_ticker = chr(x, "ticker"),
  endpoint      = endpoint,
  title         = chr(x, "title"),
  yes_outcome   = chr(x, "yes_sub_title"),
  open_time     = chr(x, "open_time"),
  close_time    = chr(x, "close_time"),
  status        = chr(x, "status"),
  result        = chr(x, "result"),
  settlement_time = chr(x, "settlement_ts"),
  total_volume  = num(x, "volume"),
  rules         = chr(x, "rules_primary")
)

# ---------------------------------------------------------------------------
# STEP A: the contracts
# ---------------------------------------------------------------------------
# 2026 Senate general-election events. Kalshi's SENATELA-26 is the Kentucky race;
# Louisiana moved to KXSENATELA-26NOV. FLS / OHS are the two specials.
senate_events <- c(
  "SENATEAK-26", "SENATEAL-26", "SENATEAR-26", "SENATECO-26", "SENATEDE-26", "SENATEFLS-26",
  "SENATEGA-26", "SENATEIA-26", "SENATEID-26", "SENATEIL-26", "SENATEKS-26", "SENATELA-26",
  "KXSENATELA-26NOV", "SENATEMA-26", "SENATEME-26", "SENATEMI-26", "SENATEMN-26", "SENATEMS-26",
  "SENATEMT-26", "SENATENC-26", "SENATENE-26", "SENATENH-26", "SENATENJ-26", "SENATENM-26",
  "SENATEOHS-26", "SENATEOK-26", "SENATEOR-26", "SENATERI-26", "SENATESC-26", "SENATESD-26",
  "SENATETN-26", "SENATETX-26", "SENATEVA-26", "SENATEWV-26", "SENATEWY-26", "CONTROLS-2026"
)

get_event_markets <- function(e) {
  live <- get_all("/markets", list(event_ticker = e), "markets")
  if (length(live) > 0) return(map_dfr(live, market_row, endpoint = "live"))
  hist <- get_all("/historical/markets", list(event_ticker = e), "markets")
  map_dfr(hist, market_row, endpoint = "hist")
}

senate_markets <- map_dfr(senate_events, get_event_markets) |>
  mutate(group = "senate", series_ticker = sub("-.*$", "", event_ticker))

# House control: "Will Democrats / Republicans win the House in 2026?"
house_markets <- get_event_markets("CONTROLH-2026") |>
  mutate(group = "house", series_ticker = "CONTROLH")

series_table <- map_dfr(kalshi_get("/series")$series, \(x) tibble(
  series_ticker = chr(x, "ticker"),
  series_title  = chr(x, "title")
))
dc_series <- series_table |>
  filter(grepl("data ?cent", series_title, ignore.case = TRUE)) |>
  pull(series_ticker)

dc_markets <- map_dfr(dc_series, \(s) {
  live <- map_dfr(get_all("/markets", list(series_ticker = s), "markets"), market_row, endpoint = "live")
  hist <- map_dfr(get_all("/historical/markets", list(series_ticker = s), "markets"), market_row, endpoint = "hist")
  bind_rows(live, hist) |> mutate(series_ticker = s)
}) |>
  distinct(market_ticker, .keep_all = TRUE) |>          # live copy wins
  filter(open_time <= "2026-11-03T23:59:59Z",
         close_time >= "2026-01-01",
         coalesce(total_volume, 0) > 0) |>
  mutate(group = "datacenter")

all_markets <- bind_rows(senate_markets, house_markets, dc_markets)

event_titles <- map_dfr(unique(all_markets$event_ticker), \(e) {
  r <- kalshi_get(paste0("/events/", e))
  tibble(event_ticker = e, event_title = if (is.null(r)) NA_character_ else chr(r$event, "title"))
})

# ---------------------------------------------------------------------------
# STEP B: labels, topics, states
# ---------------------------------------------------------------------------
state_lookup <- setNames(state.abb, state.name)
ticker_suffix <- function(t) sub("^.*-", "", t)

dc_topic <- c(
  KXDATACENTERMORATORIUM = "Moratoriums", KXDCMORATORIUMLAW = "Moratoriums",
  KXDCMORATORIUMSTATES = "Moratoriums", KXMORATORIUMCOUNT = "Moratoriums",
  KXMEDATACENTER = "Moratoriums",
  KXRATEPAYERLAW = "Power costs", KXRATEPAYERHOUSE = "Power costs",
  KXDATACENTERMEASURES = "Ballot measures",
  KXDATACENTER = "Federal & tech", KXSPACEDATACENTER = "Federal & tech",
  KXCHINADATACENTER = "Federal & tech"
)  # every other data-center series is "Buildout" (counts, capacity, spending, water)

state_in_text <- function(txt) {
  hits <- state.name[vapply(state.name, \(n) grepl(paste0("\\b", n, "\\b"), txt), logical(1))]
  if (length(hits) == 0) "" else unname(state_lookup[hits[1]])
}

dc_state <- function(series, market, title) {
  st <- sub("^KX([A-Z]{2})DATACENTERS$", "\\1", series)
  case_when(
    series == "KXDCMORATORIUMSTATES"           ~ ticker_suffix(market),
    grepl("^KX[A-Z]{2}DATACENTERS$", series) & st %in% state.abb ~ st,
    series == "KXMEDATACENTER"                 ~ "ME",
    series == "KXLOUDOUNWATERDC"               ~ "VA",
    series == "KXDATACENTERMEASURES"           ~ vapply(title, state_in_text, character(1),
                                                        USE.NAMES = FALSE),
    TRUE                                       ~ ""
  )
}

markets <- all_markets |>
  left_join(event_titles, by = "event_ticker") |>
  mutate(
    is_control = event_ticker %in% c("CONTROLS-2026", "CONTROLH-2026"),
    level   = case_when(group == "datacenter" ~ "data_center",
                        is_control ~ "national_control", TRUE ~ "race"),
    special = group == "senate" & grepl("^(KX)?SENATE[A-Z]{3}-", event_ticker),
    race_state_name = if_else(level == "race", sub(" Senate winner\\?$", "", event_title), NA_character_),
    state = case_when(level == "race" ~ unname(state_lookup[race_state_name]),
                      level == "national_control" ~ "",
                      TRUE ~ dc_state(series_ticker, market_ticker, title)),
    race = case_when(level == "race" ~ paste0(race_state_name, if_else(special, " (special)", "")),
                     level == "national_control" & group == "house" ~ "House control",
                     level == "national_control" ~ "Senate control",
                     TRUE ~ ""),
    # Party is the ticker suffix; anything other than R / D is an independent
    # (NE Osborn, MT Bodnar, ID Achilles, SD Bengs).
    yes_party = case_when(group == "datacenter" ~ "",
                          ticker_suffix(market_ticker) %in% c("R", "D") ~ ticker_suffix(market_ticker),
                          TRUE ~ "I"),
    topic = case_when(level == "race" ~ "Senate race",
                      level == "national_control" ~ race,
                      series_ticker %in% names(dc_topic) ~ unname(dc_topic[series_ticker]),
                      TRUE ~ "Buildout"),
    label = if_else(group != "datacenter",
                    paste0(race, " – ", yes_outcome, " (", yes_party, ")"),
                    paste0(event_title, " – ", yes_outcome)),
    total_volume = round(total_volume)
  ) |>
  select(group, topic, level, state, special, race, yes_party, series_ticker, event_ticker,
         event_title, market_ticker, label, title, yes_outcome, open_time, close_time, status,
         result, settlement_time, total_volume, endpoint, rules) |>
  arrange(group, topic, event_ticker, market_ticker)

# ---------------------------------------------------------------------------
# STEP C: daily candles
# ---------------------------------------------------------------------------
get_candles <- function(series_ticker, market_ticker, endpoint) {
  q <- list(start_ts = start_ts, end_ts = end_ts, period_interval = 1440)
  live_path <- paste0("/series/", series_ticker, "/markets/", market_ticker, "/candlesticks")
  hist_path <- paste0("/historical/markets/", market_ticker, "/candlesticks")
  r <- if (endpoint == "hist") NULL else kalshi_get(live_path, q)
  # Markets settled before Kalshi's historical cutoff only exist on the historical endpoint.
  if (is.null(r) || length(r$candlesticks) == 0) r <- kalshi_get(hist_path, q)
  if (is.null(r) || length(r$candlesticks) == 0) {
    warning("No candles for ", market_ticker); return(NULL)
  }
  map_dfr(r$candlesticks, \(x) tibble(
    market_ticker = market_ticker,
    end_period_ts = as.numeric(x$end_period_ts),
    yes_bid       = num(x$yes_bid, "close"),
    yes_ask       = num(x$yes_ask, "close"),
    price_close   = num(x$price, "close"),
    volume        = num(x, "volume"),
    open_interest = num(x, "open_interest")
  ))
}

raw <- pmap(list(markets$series_ticker, markets$market_ticker, markets$endpoint), get_candles)
saveRDS(list(retrieved_at = Sys.time(), cutoff = kalshi_get("/historical/cutoff"),
             markets = markets, raw = raw), "kalshi_raw_download.rds")

daily <- bind_rows(raw) |>
  mutate(
    # Candles close at midnight ET; subtract a second so each candle carries the day it covers.
    date = as_date(with_tz(as_datetime(end_period_ts - 1, tz = "UTC"), "America/New_York"))
  ) |>
  filter(date >= window_start, date <= window_end) |>
  distinct(market_ticker, date, .keep_all = TRUE) |>
  left_join(select(markets, market_ticker, event_ticker, group), by = "market_ticker") |>
  mutate(
    spread    = round(yes_ask - yes_bid, 4),
    two_sided = !is.na(yes_bid) & !is.na(yes_ask) & yes_ask > 0 & spread <= max_spread + 1e-9,
    traded    = !is.na(price_close) & coalesce(volume, 0) > 0,
    p_source  = case_when(two_sided ~ "mid", traded ~ "trade", TRUE ~ "none"),
    p_yes     = round(case_when(two_sided ~ (yes_bid + yes_ask) / 2,
                                traded ~ price_close, TRUE ~ NA_real_), 4),
    weekday   = c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")[wday(date, week_start = 7)],
    # Standard US calendar: weeks run Sunday through Saturday.
    week_start = floor_date(date, "week", week_start = 7),
    election_day = date == window_end,
    volume = round(volume, 2), open_interest = round(open_interest, 2)
  ) |>
  select(market_ticker, event_ticker, group, date, weekday, week_start, yes_bid, yes_ask, spread,
         price_close, volume, open_interest, p_yes, p_source, election_day) |>
  arrange(market_ticker, date)

# ---------------------------------------------------------------------------
# STEP D: weekly per contract (Sun-Sat)
# ---------------------------------------------------------------------------
last_valid <- function(x) if (all(is.na(x))) NA_real_ else last(na.omit(x))

weekly <- daily |>
  group_by(market_ticker, event_ticker, group, week_start) |>
  summarise(
    p_close          = last_valid(p_yes),
    p_close_pre_eday = last_valid(p_yes[!election_day]),
    p_mean           = round(if (all(is.na(p_yes))) NA_real_ else mean(p_yes, na.rm = TRUE), 4),
    days_observed    = n(),
    days_priced      = sum(!is.na(p_yes)),
    days_usable      = sum(p_source == "mid"),
    volume           = round(sum(volume, na.rm = TRUE), 2),
    open_interest_end = last(open_interest),
    .groups = "drop"
  ) |>
  mutate(
    week_end       = week_start + 6,
    days_in_window = as.integer(pmin(week_end, window_end) - pmax(week_start, window_start)) + 1L,
    partial_week   = days_in_window < 7
  ) |>
  select(market_ticker, event_ticker, group, week_start, week_end, days_in_window, partial_week,
         days_observed, days_priced, days_usable, p_close, p_close_pre_eday, p_mean, volume,
         open_interest_end) |>
  arrange(market_ticker, week_start)

# ---------------------------------------------------------------------------
# STEP E: one row per Senate race (or Senate control) per day / week
# ---------------------------------------------------------------------------
sum_or_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
race_keys <- c("event_ticker", "level", "state", "special", "race")
senate_info <- markets |> filter(group == "senate") |>
  select(market_ticker, all_of(race_keys), yes_party)

party_wide <- function(df, keys, value, prefix, info = senate_info, parties = c("R", "D", "I")) {
  df |>
    inner_join(info, by = c("market_ticker", "event_ticker")) |>
    filter(yes_party %in% parties) |>
    group_by(across(all_of(c(keys, "yes_party")))) |>
    summarise(v = sum_or_na(.data[[value]]), .groups = "drop") |>
    mutate(yes_party = factor(yes_party, levels = parties)) |>
    pivot_wider(names_from = yes_party, values_from = v, names_prefix = prefix,
                names_expand = TRUE)
}

senate_daily <- party_wide(daily, c(race_keys, "date", "weekday", "week_start", "election_day"),
                           "p_yes", "p_") |>
  left_join(party_wide(daily, c(race_keys, "date"), "volume", "v_"), by = c(race_keys, "date")) |>
  mutate(
    volume    = round(pmap_dbl(list(v_R, v_D, v_I), \(...) sum_or_na(c(...))), 2),
    p_not_r   = round(1 - p_R, 4),
    sum_check = if_else(is.na(p_R), NA_real_, round(p_R + coalesce(p_D, 0) + coalesce(p_I, 0), 4))
  ) |>
  select(all_of(race_keys), date, weekday, week_start, election_day, p_R, p_D, p_I, volume,
         p_not_r, sum_check) |>
  arrange(level, race, date)

week_keys <- c(race_keys, "week_start", "week_end", "days_in_window", "partial_week")
senate_weekly <- party_wide(weekly, week_keys, "p_close", "p_") |>
  left_join(party_wide(weekly, week_keys, "p_close_pre_eday", "pre_"), by = week_keys) |>
  left_join(party_wide(weekly, week_keys, "volume", "v_"), by = week_keys) |>
  left_join(party_wide(weekly, week_keys, "days_usable", "u_"), by = week_keys) |>
  mutate(
    p_not_r          = round(1 - p_R, 4),
    logit_not_r      = round(qlogis(pmin(pmax(p_not_r, 0.01), 0.99)), 4),
    # R + D + I should be close to 1; big gaps mean a thin market or a mislabeled party.
    sum_check        = if_else(is.na(p_R), NA_real_, round(p_R + coalesce(p_D, 0) + coalesce(p_I, 0), 4)),
    p_R_pre_eday     = pre_R, p_D_pre_eday = pre_D, p_I_pre_eday = pre_I,
    p_not_r_pre_eday = round(1 - pre_R, 4),
    days_usable      = u_R,                 # usable days in the Republican contract
    volume           = round(pmap_dbl(list(v_R, v_D, v_I), \(...) sum_or_na(c(...))), 2)
  ) |>
  select(all_of(week_keys), p_R, p_D, p_I, p_not_r, logit_not_r, sum_check, p_R_pre_eday,
         p_D_pre_eday, p_I_pre_eday, p_not_r_pre_eday, days_usable, volume) |>
  arrange(level, race, week_start)

# ---------------------------------------------------------------------------
# STEP F: chamber control (Senate and House), one row per chamber per day / week
# ---------------------------------------------------------------------------
# p_D is the price of the "Democrats win" contract and p_R of "Republicans win";
# the two should add up to about 1 (sum_check).
control_info <- markets |> filter(level == "national_control") |>
  transmute(market_ticker, event_ticker, yes_party,
            chamber = if_else(group == "house", "House", "Senate"))
ctrl_keys <- c("chamber", "event_ticker")
dr <- c("D", "R")

control_daily <- party_wide(daily, c(ctrl_keys, "date", "weekday", "week_start", "election_day"),
                            "p_yes", "p_", control_info, dr) |>
  left_join(party_wide(daily, c(ctrl_keys, "date"), "volume", "v_", control_info, dr),
            by = c(ctrl_keys, "date")) |>
  mutate(
    sum_check = round(p_D + p_R, 4),
    volume    = round(pmap_dbl(list(v_D, v_R), \(...) sum_or_na(c(...))), 2)
  ) |>
  select(all_of(ctrl_keys), date, weekday, week_start, election_day, p_D, p_R, sum_check, volume) |>
  arrange(chamber, date)

ctrl_week_keys <- c(ctrl_keys, "week_start", "week_end", "days_in_window", "partial_week")
control_weekly <- party_wide(weekly, ctrl_week_keys, "p_close", "p_", control_info, dr) |>
  left_join(party_wide(weekly, ctrl_week_keys, "p_close_pre_eday", "pre_", control_info, dr), by = ctrl_week_keys) |>
  left_join(party_wide(weekly, ctrl_week_keys, "volume", "v_", control_info, dr), by = ctrl_week_keys) |>
  left_join(party_wide(weekly, ctrl_week_keys, "days_usable", "u_", control_info, dr), by = ctrl_week_keys) |>
  mutate(
    sum_check    = round(p_D + p_R, 4),
    p_D_pre_eday = pre_D, p_R_pre_eday = pre_R,
    logit_D      = round(qlogis(pmin(pmax(p_D, 0.01), 0.99)), 4),
    days_usable  = u_D,                     # usable days in the Democratic contract
    volume       = round(pmap_dbl(list(v_D, v_R), \(...) sum_or_na(c(...))), 2)
  ) |>
  select(all_of(ctrl_week_keys), p_D, p_R, sum_check, p_D_pre_eday, p_R_pre_eday, logit_D,
         days_usable, volume) |>
  arrange(chamber, week_start)

# ---------------------------------------------------------------------------
# Write
# ---------------------------------------------------------------------------
write_csv(markets,       "kalshi_markets.csv",       na = "")
write_csv(daily,         "kalshi_daily.csv",         na = "")
write_csv(weekly,        "kalshi_weekly.csv",        na = "")
write_csv(senate_daily,  "kalshi_senate_daily.csv",  na = "")
write_csv(senate_weekly, "kalshi_senate_weekly.csv", na = "")
write_csv(control_daily,  "kalshi_control_daily.csv",  na = "")
write_csv(control_weekly, "kalshi_control_weekly.csv", na = "")

message(sprintf("Wrote %d contracts, %d contract-days, %d contract-weeks, %d race-weeks, %d chamber-weeks.",
                nrow(markets), nrow(daily), nrow(weekly), nrow(senate_weekly), nrow(control_weekly)))

# Weeks worth a second look: prices that don't add up, or no usable book.
senate_weekly |>
  filter(abs(sum_check - 1) > 0.10 | days_usable == 0) |>
  select(race, week_start, p_R, p_D, p_I, sum_check, days_usable) |>
  print(n = 20)
