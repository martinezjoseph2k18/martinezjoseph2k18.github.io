# Kalshi 2026 midterm panel: Senate races + chamber control -> daily -> weekly
# Builds on the team's one-race workflow (same helpers, same field names).
# Public endpoints, no API key. Not run against live data yet.

library(httr2)
library(dplyr)
library(purrr)
library(readr)
library(tibble)
library(lubridate)
library(tidyr)

base_url <- "https://external-api.kalshi.com/trade-api/v2"

kalshi_get <- function(path, query = list()) {
  request(paste0(base_url, path)) |>
    req_url_query(!!!query) |>
    req_timeout(60) |>
    req_retry(max_tries = 5) |>
    req_throttle(rate = 10) |>          # stay well under the public rate limit
    req_perform() |>
    resp_body_json(simplifyVector = FALSE)
}

field <- function(x, name) {
  value <- x[[name]]
  if (is.null(value) || length(value) == 0) NA_character_ else as.character(value)
}

# ---------------------------------------------------------------------------
# STEP A: 2026 midterm contracts only
# ---------------------------------------------------------------------------
# A plain "senate" title search returns ~200 events: 2028 races, foreign
# senates, state senates, primaries/nominees, confirmations, bills,
# leadership races and combo bets. Instead, keep only the series that are
# general-election races or chamber control, then only their 2026 events.

include_seat_counts <- FALSE   # Senate seat-count ladders (opened Dec 2025 - May 2026)

series_table <- map_dfr(kalshi_get("/series")$series, \(x) tibble(
  series_ticker = field(x, "ticker"),
  title         = field(x, "title"),
  category      = field(x, "category")
))

# Kalshi naming:
#   SENATEGA, SENATEMI, ...  one series per state race (SENATEOHS / SENATEFLS = specials)
#   KXSENATELA               Louisiana (moved to a new series in late 2025)
#   CONTROLS / CONTROLH      Senate / House control
#   KXDSENATESEATS, ...      seat-count ladders (optional)
race_rx    <- "^(KX)?SENATE[A-Z]{2}S?$"
control_rx <- "^CONTROL[SH]$"
seats_rx   <- "^(KX)?[DR]SENATESEATSH?$"

series_flagged <- series_table |>
  mutate(
    race_state = sub("^(KX)?SENATE([A-Z]{2}).*$", "\\2", series_ticker),
    type = case_when(
      grepl(race_rx, series_ticker) & race_state %in% state.abb ~ "race",
      grepl(control_rx, series_ticker)                          ~ "national_control",
      include_seat_counts & grepl(seats_rx, series_ticker)      ~ "seat_count",
      TRUE ~ NA_character_)
  )

midterm_series <- filter(series_flagged, !is.na(type))

get_markets <- function(series_ticker) {
  records <- list(); cursor <- ""
  repeat {
    q <- list(series_ticker = series_ticker, limit = 1000)
    if (nzchar(cursor)) q$cursor <- cursor
    r <- kalshi_get("/markets", q)
    records <- c(records, r$markets)
    cursor <- r$cursor
    if (is.null(cursor) || !nzchar(cursor)) break
  }
  records
}

all_markets <- map2_dfr(midterm_series$series_ticker, midterm_series$type, \(s, type) {
  map_dfr(get_markets(s), \(x) tibble(
    series_ticker = s,
    level         = type,
    market_ticker = field(x, "ticker"),
    event_ticker  = field(x, "event_ticker"),
    title         = field(x, "title"),
    yes_outcome   = field(x, "yes_sub_title"),
    open_time     = field(x, "open_time"),
    close_time    = field(x, "close_time"),
    status        = field(x, "status"),
    rules         = field(x, "rules_primary")
  ))
})

# 2026 cycle only. Races and control use -26 / -2026 / -26NOV; seat counts
# are labeled by Congress, and the 120th Congress (-27) is elected in 2026.
all_markets <- all_markets |>
  mutate(is_2026 = if_else(level == "seat_count",
                           grepl("-27$", event_ticker),
                           grepl("-(20)?26(NOV)?$", event_ticker)))

suffix <- function(ticker) sub("^.*-", "", ticker)

candidates <- all_markets |>
  filter(is_2026) |>
  mutate(
    office = if_else(series_ticker == "CONTROLH", "House", "Senate"),
    # State comes from the title, not the ticker: Kalshi's SENATELA-26 is
    # actually the Kentucky race (Louisiana is KXSENATELA-26NOV).
    state_name = if_else(level == "race",
                         sub("^.*Senate race in (.+)\\?$", "\\1", title), NA_character_),
    state   = state.abb[match(state_name, state.name)],
    special = level == "race" & nchar(sub("^(KX)?SENATE", "", series_ticker)) == 3,
    # Party is in the ticker suffix; yes_outcome is the candidate's name.
    yes_party = case_when(
      level == "seat_count"  ~ NA_character_,
      suffix(market_ticker) == "R" ~ "R",
      suffix(market_ticker) == "D" ~ "D",
      TRUE ~ "I"),           # independents / third parties (NE Osborn, MT Bodnar, ...)
    opened_by_jan = as.Date(open_time) <= as.Date("2026-01-31"),
    # Default selection: R and D markets for every race, plus chamber control.
    use = level %in% c("race", "national_control") & yes_party %in% c("R", "D")
  ) |>
  select(office, level, state, special, series_ticker, event_ticker, market_ticker, yes_party,
         yes_outcome, title, open_time, opened_by_jan, close_time, status, use, rules) |>
  arrange(office, desc(level), state, event_ticker, market_ticker)

stopifnot(!any(candidates$level == "race" & is.na(candidates$state)))

# Review this file. To override the default selection, change `use` and save
# a copy as selected_markets.csv; Step B uses that copy when it exists.
write_csv(candidates, "kalshi_midterm_candidates.csv")

# Audit: Senate-titled series that were left out, and non-2026 events.
bind_rows(
  series_flagged |>
    filter(is.na(type), grepl("senate|congress|house", title, ignore.case = TRUE)) |>
    transmute(layer = "series", ticker = series_ticker, title,
              reason = "not a general-election race or chamber-control series"),
  all_markets |> filter(!is_2026) |> distinct(event_ticker, .keep_all = TRUE) |>
    transmute(layer = "event", ticker = event_ticker, title, reason = "not the 2026 cycle")
) |>
  write_csv("kalshi_midterm_excluded.csv")

candidates |> count(office, level, yes_party, use) |> print()

# ---------------------------------------------------------------------------
# STEP B: daily prices for the selected contracts
# Uses selected_markets.csv (the team's hand-edited copy) if it exists,
# otherwise the default selection from Step A.
# ---------------------------------------------------------------------------
selected_file <- if (file.exists("selected_markets.csv")) "selected_markets.csv" else
  "kalshi_midterm_candidates.csv"
message("Step B: using ", selected_file)

selected <- read_csv(selected_file, show_col_types = FALSE) |>
  filter(use)
stopifnot("series_ticker" %in% names(selected))

start_ts <- as.integer(as.POSIXct("2026-01-01 00:00:00", tz = "UTC"))
# Nov 4 00:00 UTC = 7pm ET on Election Day, so Election Day itself is kept
# but results-night trading is not.
end_ts <- as.integer(min(
  floor_date(now(tzone = "UTC"), "day"),
  as.POSIXct("2026-11-04 00:00:00", tz = "UTC")
))

get_daily <- function(series_ticker, market_ticker) {
  h <- kalshi_get(
    paste0("/series/", series_ticker, "/markets/", market_ticker, "/candlesticks"),
    list(start_ts = start_ts, end_ts = end_ts, period_interval = 1440)
  )
  if (length(h$candlesticks) == 0) {
    warning("No candles for ", market_ticker); return(NULL)
  }
  map_dfr(h$candlesticks, \(x) tibble(
    market_ticker  = market_ticker,
    period_end_utc = as.POSIXct(as.numeric(x$end_period_ts), origin = "1970-01-01", tz = "UTC"),
    yes_price      = as.numeric(field(x$price,   "close_dollars")),
    yes_bid        = as.numeric(field(x$yes_bid, "close_dollars")),
    yes_ask        = as.numeric(field(x$yes_ask, "close_dollars")),
    volume         = as.numeric(field(x, "volume_fp")),
    open_interest  = as.numeric(field(x, "open_interest_fp"))
  ))
}

raw <- pmap(list(selected$series_ticker, selected$market_ticker), get_daily)
saveRDS(list(retrieved_at = Sys.time(), selected = selected, raw = raw),
        "kalshi_raw_download.rds")

daily <- bind_rows(raw) |>
  distinct(market_ticker, period_end_utc, .keep_all = TRUE) |>
  left_join(selected |> select(office, level, state, event_ticker, market_ticker, yes_party),
            by = "market_ticker") |>
  mutate(
    # A candle ending 00:00 UTC on day t covers UTC day t-1 (about 7pm-7pm ET).
    utc_day = as_date(period_end_utc - 1),
    spread  = yes_ask - yes_bid,
    mid     = (yes_bid + yes_ask) / 2,
    # Empty or near-empty order book: bid 0 / ask 1 gives a meaningless 0.50 mid.
    thin_book = is.na(spread) | spread > 0.10,
    p_yes   = if_else(thin_book, NA_real_, mid)
  ) |>
  arrange(office, level, state, market_ticker, utc_day)

write_csv(daily, "kalshi_midterm_daily.csv")

# ---------------------------------------------------------------------------
# STEP C: weekly panel (Monday-start weeks, matching the other sources)
# ---------------------------------------------------------------------------
weekly_market <- daily |>
  mutate(week = floor_date(utc_day, "week", week_start = 1)) |>
  group_by(office, level, state, event_ticker, market_ticker, yes_party, week) |>
  summarise(
    p_close     = if (all(is.na(p_yes))) NA_real_ else last(na.omit(p_yes)),
    p_mean      = mean(p_yes, na.rm = TRUE),
    volume      = sum(volume, na.rm = TRUE),
    days_usable = sum(!is.na(p_yes)),
    .groups = "drop"
  )

write_csv(weekly_market, "kalshi_midterm_weekly_by_market.csv")

# One row per race (or chamber) per week. Main measure: p_not_r, the
# probability Republicans LOSE the seat / chamber. It works in every race,
# including those where the main challenger is an independent (NE, MT).
weekly <- weekly_market |>
  filter(yes_party %in% c("R", "D", "I")) |>
  select(office, level, state, event_ticker, yes_party, week, p_close) |>
  pivot_wider(names_from = yes_party, values_from = p_close,
              names_prefix = "p_", values_fn = mean)

for (col in c("p_R", "p_D", "p_I")) if (!col %in% names(weekly)) weekly[[col]] <- NA_real_

weekly <- weekly |>
  mutate(
    p_not_r     = 1 - p_R,
    logit_not_r = qlogis(pmin(pmax(p_not_r, 0.01), 0.99)),
    # R + D + I should be close to 1; large gaps mean a thin market or a
    # mislabeled party.
    sum_check   = p_R + coalesce(p_D, 0) + coalesce(p_I, 0)
  ) |>
  arrange(office, level, state, week)

write_csv(weekly, "kalshi_midterm_weekly.csv")

weekly |>
  filter(abs(sum_check - 1) > 0.10) |>
  select(office, state, week, p_R, p_D, p_I, sum_check) |>
  print(n = 20)

