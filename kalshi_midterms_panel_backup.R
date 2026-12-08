# Kalshi 2026 Senate panel: all selected markets -> daily -> weekly
# Builds on the team's one-race workflow (same helpers, same field names).
# Public endpoints, no API key. Not run against live data yet.

library(httr2)
library(dplyr)
library(purrr)
library(readr)
library(tibble)
library(lubridate)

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
# STEP A: candidate list for the team to review
# ---------------------------------------------------------------------------
series_table <- map_dfr(kalshi_get("/series")$series, \(x) tibble(
  series_ticker = field(x, "ticker"),
  title         = field(x, "title"),
  category      = field(x, "category")
))

senate_series <- series_table |>
  filter(grepl("senate", title, ignore.case = TRUE))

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

candidates <- map_dfr(senate_series$series_ticker, \(s) {
  map_dfr(get_markets(s), \(x) tibble(
    series_ticker = s,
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

# Open this in Excel, keep only 2026 general-election rows, and fill in
# three columns: state, yes_party ("D" or "R"), use (TRUE/FALSE).
# Keep both the D and R market for each race if they exist; it lets you
# check that D + R is close to 1.
write_csv(candidates |> mutate(state = NA, yes_party = NA, use = NA),
          "kalshi_senate_candidates.csv")

# ---------------------------------------------------------------------------
# STEP B: after the team fills in the CSV (save it as selected_markets.csv)
# ---------------------------------------------------------------------------
selected <- read_csv("selected_markets.csv", show_col_types = FALSE) |>
  filter(use)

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
  left_join(selected |> select(market_ticker, state, yes_party), by = "market_ticker") |>
  mutate(
    # A candle ending 00:00 UTC on day t covers UTC day t-1 (about 7pm-7pm ET).
    utc_day = as_date(period_end_utc - 1),
    spread  = yes_ask - yes_bid,
    mid     = (yes_bid + yes_ask) / 2,
    # Empty or near-empty order book: bid 0 / ask 1 gives a meaningless 0.50 mid.
    thin_book = is.na(spread) | spread > 0.10,
    # Main measure: Democratic win probability, same direction for every race.
    p_dem   = if_else(yes_party == "D", mid, 1 - mid),
    p_dem   = if_else(thin_book, NA_real_, p_dem)
  ) |>
  arrange(state, market_ticker, utc_day)

write_csv(daily, "kalshi_senate_daily.csv")

# ---------------------------------------------------------------------------
# STEP C: weekly panel (Monday-start weeks, matching the other sources)
# ---------------------------------------------------------------------------
weekly <- daily |>
  mutate(week = floor_date(utc_day, "week", week_start = 1)) |>
  group_by(state, market_ticker, yes_party, week) |>
  summarise(
    p_dem_close   = if (all(is.na(p_dem))) NA_real_ else last(na.omit(p_dem)),
    p_dem_mean    = mean(p_dem, na.rm = TRUE),
    volume        = sum(volume, na.rm = TRUE),
    days_usable   = sum(!is.na(p_dem)),
    .groups = "drop"
  ) |>
  mutate(logit_dem = qlogis(pmin(pmax(p_dem_close, 0.01), 0.99)))

write_csv(weekly, "kalshi_senate_weekly.csv")

# Consistency check: for races with both a D and an R market, p_dem from each
# should be close. Large gaps point to a mislabeled yes_party or a thin market.
weekly |>
  group_by(state, week) |>
  filter(n_distinct(yes_party) == 2) |>
  summarise(gap = diff(range(p_dem_close, na.rm = TRUE)), .groups = "drop") |>
  arrange(desc(gap)) |>
  print(n = 20)

