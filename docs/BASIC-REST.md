# Crypto, options, news and screeners

All 19 operations below are pure, bodyless GETs. Supply raw path segments
and symbols, including the slash in `KIP/USD`. The transport must encode
each segment and query value once. Use `decodeHttpResponse` with the status
and bytes. Only 200 selects the typed success decoder. Errors such as
400, 403 and 429 produce `UnexpectedStatus`, even for a well-formed page.

The [installed example](../examples/offline-consumer/app/Basic.hs) builds
and decodes every operation. Start with `Alpaca.MarketData.Common` and the
module for your family. `HistoryQuery` carries symbols, start, end, limit,
sort and token. `defaultHistory symbols` omits optional filters. Use
`DateOnly` or `AtUTC` for either inclusive boundary and for `updated_since`.
Dates stay dates on the wire and compare as midnight UTC locally. Use fixed
bounds when resuming. The shared sort default is ascending, except for
news which defaults to descending update time. On symbol-first routes,
`Asc` and `Desc` select time order within each symbol. A new symbol can
start earlier than the previous symbol ended. Grouped pages keep array
order within a symbol. Traversing the map uses key order, so flattening
it cannot recover cross-symbol wire order.

* Crypto and option history accept 1–10,000 rows per page across all
  symbols, default 1,000. Bar intervals are 1–59 minutes, 1–23 hours, one
  day, one week or 1, 2, 3, 4, 6 or 12 months. Builders use long unit names.
* Use `nextHistoryPage` with `cryptoPageToken`, `optionPageToken` or
  `nextNewsToken` and the original query. Retain the same location,
  timeframe and news switches. For snapshots and chains use
  `nextSnapshotPage`, keeping the contracts or underlying and filters fixed.
  An empty result can have a continuation. A null cursor ends traversal.
  Strict pages reject missing and empty cursors. Callers must bound the number of
  requests and detect repeated tokens.
* The original `cryptoBars`, `cryptoQuotes`, `cryptoTrades`, `optionBars` and
  `optionTrades` still take `MarketQuery` and decode the more permissive
  shared pages. These require the cursor key but accept an empty string.
  Inspect `symbolPageToken` first. The legacy helper treats an empty string
  like null and can stop on malformed input. Use the `With` builders for date bounds and family-specific
  required fields. `newsArticles` and `nextNewsPage` still take `NewsQuery`.
  Both news interfaces validate the same article schema.

Redact [page tokens](../src/Alpaca/Models.hs) before logging.
Derived `Show` can expose them inside queries, pages and endpoints.

## Operation matrix

Paths and operation IDs use the spelling in the pinned US OpenAPI,
including lowercase `optionBars`. Path parameters are required. An
asterisk marks a required query key. The following groups abbreviate
the query column.

| Group | Keys |
| --- | --- |
| H | `symbols`*, `start`, `end`, `limit`, `page_token`, `sort` |
| S | `feed`, `updated_since`, `limit`, `page_token` |
| C | `type`, `strike_price_gte`, `strike_price_lte`, `expiration_date`, `expiration_date_gte`, `expiration_date_lte`, `root_symbol` |

| Operation ID | Path | Public builder | Query | Successful payload |
| --- | --- | --- | --- | --- |
| CryptoBars | `/v1beta3/crypto/{loc}/bars` | `cryptoBarsWith` | H, `timeframe`* | `bars` map of arrays and cursor |
| CryptoQuotes | `/v1beta3/crypto/{loc}/quotes` | `cryptoQuotesWith` | H | `quotes` map of arrays and cursor |
| CryptoTrades | `/v1beta3/crypto/{loc}/trades` | `cryptoTradesWith` | H | `trades` map of arrays and cursor |
| CryptoLatestBars | `/v1beta3/crypto/{loc}/latest/bars` | `cryptoLatestBars` | `symbols`* | `bars` map |
| CryptoLatestOrderbooks | `/v1beta3/crypto/{loc}/latest/orderbooks` | `cryptoLatestOrderbooks` | `symbols`* | `orderbooks` map |
| CryptoLatestQuotes | `/v1beta3/crypto/{loc}/latest/quotes` | `cryptoLatestQuotes` | `symbols`* | `quotes` map |
| CryptoLatestTrades | `/v1beta3/crypto/{loc}/latest/trades` | `cryptoLatestTrades` | `symbols`* | `trades` map |
| CryptoSnapshots | `/v1beta3/crypto/{loc}/snapshots` | `cryptoSnapshots` | `symbols`* | `snapshots` map |
| optionBars | `/v1beta1/options/bars` | `optionBarsWith` | H, `timeframe`* | `bars` map of arrays, cursor, optional currency |
| OptionTrades | `/v1beta1/options/trades` | `optionTradesWith` | H | `trades` map of arrays, cursor, optional currency |
| OptionLatestQuotes | `/v1beta1/options/quotes/latest` | `optionLatestQuotes` | `symbols`*, `feed` | `quotes` map |
| OptionLatestTrades | `/v1beta1/options/trades/latest` | `optionLatestTrades` | `symbols`*, `feed` | `trades` map |
| OptionSnapshots | `/v1beta1/options/snapshots` | `optionSnapshots` | `symbols`*, S | `snapshots` map and cursor |
| OptionChain | `/v1beta1/options/snapshots/{underlying_symbol}` | `optionChain` | S, C | `snapshots` map and cursor |
| OptionMetaConditions | `/v1beta1/options/meta/conditions/{ticktype}` | `optionMetaConditions` | — | Bare condition code map |
| OptionMetaExchanges | `/v1beta1/options/meta/exchanges` | `optionMetaExchanges` | — | Bare venue code map |
| News | `/v1beta1/news` | `newsArticlesWith` | `start`, `end`, `sort`, `symbols`, `limit`, `include_content`, `exclude_contentless`, `page_token` | `news` array and cursor |
| MostActives | `/v1beta1/screener/stocks/most-actives` | `mostActives` | `by`, `top` | `most_actives` array and update time |
| Movers | `/v1beta1/screener/{market_type}/movers` | `movers` | `top` | `gainers`, `losers`, market and update time |

## Reading the results

Market timestamps preserve nanoseconds and prices use `Scientific`. Maps
may omit requested symbols. Both snapshot families allow absent
`latestTrade`, `latestQuote`, `minuteBar`, `dailyBar` and `prevDailyBar`.
An empty snapshot is valid. Known components must be complete when present.
Extra fields are ignored. Unknown values of closed enumerations such as the
taker side and screener market fail decoding.

### Alpaca.MarketData.Crypto

All eight routes support the schema selectors `Us` (`us`), `Us1` (`us-1`),
`Eu1` (`eu-1`), `Us2` (`us-2`) and `Bs1` (`bs-1`). The location descriptions
name Alpaca US and Kraken US and EU only. Service for the last two values
remains unverified. Historical quotes at `us-1` start on 14 October 2025
according to the [limits audit](BASIC-ACCESS.md#crypto-history).
The documented anonymous exception names historical crypto. Do not rely
on anonymous access to latest values or snapshots.

Volume and sizes can be fractional. Midpoint bars can have zero trades.
Each print has an ID and taker side `B`, `S` or `-` (unknown). Order books
have a timestamp and ordered bid and ask arrays. Either side may be empty,
and both must be present.

### Alpaca.MarketData.Options

A contract list takes 1–100 symbols. History has no feed selector.
Use older history ending at least 15 minutes ago on Basic. Set
`Just Indicative` for latest quotes and trades, or set
`snapshotFeed = Just Indicative` on `defaultSnapshotQuery` for snapshots
and chains. Quotes are modified and trades delayed. The omitted feed is
account-dependent. `Opra` needs separate entitlement. Conditions use a
single string. Look up `trade` and `quote` codes separately, without a tape.

For snapshots and chains, choose a 1–1,000 row page
limit (default 100). A page may be empty. A trade or quote at the update
boundary qualifies. Chains take one underlying and return contract keys.
Start with `defaultChainFilters`. Select `Call` or `Put`, inclusive strike or
date bounds, an exact expiration and a root symbol independently. An exact
date must satisfy any given bounds. Greeks and implied volatility can be
omitted independently. Missing calculations alone do not prove a denial.
Check the quote sides, availability of an underlying SIP trade, same-day
expiry and whether implied volatility could be solved. When available, Greeks include delta, gamma, theta,
vega and rho.

### Alpaca.MarketData.News

Use `defaultHistory []` to omit symbols. News sorts by update time, newest
first by default. Request 1–50 items, default 10. `NewsContent` controls
whether to include article content and whether to exclude articles without
content. Either flag may be omitted, true or false. Content and distinct
images are required and can be empty. Decoding yields `Just ""` for empty
content. Missing or null URLs both give `Nothing`. Supplied URLs must be
[URIs](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.2).
Article text can contain HTML. Creation and update times accept
[RFC 3339 fractions](https://www.rfc-editor.org/rfc/rfc3339.html#section-5.6)
of any length. `UTCTime` retains the first twelve fractional digits and
discards any finer precision.

### Alpaca.MarketData.Screener

Rank stocks by `ByVolume` (the default) or `ByTrades` and request 1–100
results. For `movers` select `Stocks` or `Crypto` and request 1–50 per side.
Both default to ten. Price changes retain their sign. The screener's
pricing methodology does not grant direct SIP access.

## Evidence and scope

The [US Market Data OpenAPI](https://docs.alpaca.markets/openapi/market-data-api.json)
1.1 snapshot dated 28 December 2026 has SHA-256
`b5ff02e6cdb20dba3ebb9f7bc7ee71c4251e4413b9a8f808a47462e16ddaec2f`.
The [27 December audit](BASIC-ACCESS.md#baseline-availability-checks)
recorded HTTP 200 on these paths for US crypto, option history and metadata,
indicative option data, symbol-filtered news and stock screeners.
[Restricted access](BASIC-ACCESS.md#restricted-access)
is separate. These offline tests make no new availability claims.
The optional broker header `End-User-Id` is outside retail Basic.
The [Client Basic REST guide](https://hackage.haskell.org/package/alpaca-market-data-client-0.1.0.1/src/docs/BASIC-REST.md) maps these operations
to `fetchBasic` for HTTP and `replayBasic` for offline replies.

Use the [package checks](../README.md#verify-the-package). Each operation ID
names a minimal request and response check in [BasicSpec](../test/BasicSpec.hs)
and a populated encoding check in the [safety suite](../integration/Main.hs).
The [consumer](../examples/offline-consumer/app/Basic.hs) has its own
[synthetic inputs](FIXTURE-PROVENANCE.md) and runs without credentials.
