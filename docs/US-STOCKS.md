# US stock REST contracts

Import `Alpaca.MarketData.Stocks` for all 18 GETs under `/v2/stocks/`.
For just the response types, import `Alpaca.MarketData.Stocks.Responses`.
The [offline consumer](../examples/offline-consumer/app/Main.hs) builds
and decodes each one. The library produces unescaped path segments and
query pairs. Encode each once and call `decodeHttpResponse` with the
returned status and bytes. Only HTTP 200 carries a successful result.

## Choosing an interface

- Start with `defaultStockHistory`. Supply a symbol or a list separately.
  Set `stockFeed = Just Iex` for IEX. Set `stockAsOf = Just (AsOf day)`
  to identify an entity on that date. Earlier rows from a rename can
  appear under the requested name. `Just NoMapping` sends `asof=-`.
  Latest requests use the original symbol without historical mapping.
- Use `OnDate` for YYYY-MM-DD or `AtTime` for a UTC timestamp. Both
  bounds are inclusive. Local ordering checks treat dates as midnight
  UTC and send them unchanged. Use explicit fixed timestamps when
  resuming. `stockLimit` is 1–10,000 across all symbols, default 1,000.
  Even an empty page can continue. Pass `pageToken` or `singlePageToken`
  and the current filters to `nextStockPage`. Keep the same symbols,
  timeframe and adjustments. Stop on a null cursor. Missing and empty
  cursors fail decoding. Callers must bound traversal and detect cycles.
- Choose `Minutes` 1–59, `Hours` 1–23, `Day`, `Week` or `Months` 1, 2,
  3, 4, 6 or 12 from `Alpaca.MarketData.Common`. The builder emits the
  long spellings of the documented units. An empty adjustment list
  selects the provider default of raw. A nonempty list uses one key
  with comma-separated `raw`, `split`, `dividend`, `spin-off` or `all`.
- Latest values and snapshots take `LatestOptions`, e.g.
  `LatestOptions (Just (Latest Iex)) (Just "EUR")`. Currency defaults
  to USD. Builders check the three uppercase ASCII letters of an ISO
  4217 code. The provider determines which codes it supports.
- Existing `stockBars`, `stockTrades` and `stockQuotes` callers keep
  `MarketQuery` and the shared, more permissive multi-asset page types.
  Use the `With` builders below for all parameters, response currency,
  stock-specific required fields and full trade metadata.

## Operation matrix

Paths are relative to `/v2/stocks/`. Path parameters and query keys
marked with * are required. The groups expand to the following query keys.

| Group | Keys |
| --- | --- |
| H | `start`, `end`, `limit`, `asof`, `feed`, `currency`, `page_token`, `sort` |
| B | All H keys plus `timeframe`* and `adjustment` |
| L | `feed`, `currency` |

| Operation ID | Path | Public builder | Query | Successful payload |
| --- | --- | --- | --- | --- |
| StockAuctions | `auctions` | `stockAuctions` | `symbols`*, H | `auctions` map of daily arrays |
| StockAuctionSingle | `{symbol}/auctions` | `stockAuctionSingle` | H | `auctions` daily array |
| StockBars | `bars` | `stockBarsWith` | `symbols`*, B | `bars` map of bar arrays |
| StockBarSingle | `{symbol}/bars` | `stockBarSingle` | B | `bars` array |
| StockQuotes | `quotes` | `stockQuotesWith` | `symbols`*, H | `quotes` map of quote arrays |
| StockQuoteSingle | `{symbol}/quotes` | `stockQuoteSingle` | H | `quotes` array |
| StockTrades | `trades` | `stockTradesWith` | `symbols`*, H | `trades` map of trade arrays |
| StockTradeSingle | `{symbol}/trades` | `stockTradeSingle` | H | `trades` array |
| StockLatestBars | `bars/latest` | `stockLatestBars` | `symbols`*, L | `bars` map of minute bars |
| StockLatestBarSingle | `{symbol}/bars/latest` | `stockLatestBarSingle` | L | `bar` |
| StockLatestQuotes | `quotes/latest` | `stockLatestQuotes` | `symbols`*, L | `quotes` map of quotes |
| StockLatestQuoteSingle | `{symbol}/quotes/latest` | `stockLatestQuoteSingle` | L | `quote` |
| StockLatestTrades | `trades/latest` | `stockLatestTrades` | `symbols`*, L | `trades` map of eligible trades |
| StockLatestTradeSingle | `{symbol}/trades/latest` | `stockLatestTradeSingle` | L | `trade` |
| StockSnapshots | `snapshots` | `stockSnapshots` | `symbols`*, L | Bare symbol map |
| StockSnapshotSingle | `{symbol}/snapshot` | `stockSnapshotSingle` | L | Flat snapshot |
| StockMetaConditions | `meta/conditions/{ticktype}` | `stockMetaConditions` | `tape`* | Condition code to name |
| StockMetaExchanges | `meta/exchanges` | `stockMetaExchanges` | `feed` | Exchange code to venue |

History requires `next_page_token`. Single history and latest responses
require `symbol`. All history and latest envelopes can include `currency`.
Maps can omit symbols. Each auction day has `d`, opening `o` and closing
`c` arrays. Each print has a timestamp, exchange, price and one condition
flag. Size is optional.

Bar volume and count are integral, and VWAP is required. Prices use
`Scientific`. Timestamps preserve nanoseconds. Trade IDs are unsigned
64-bit values. Quote and trade conditions are ordered arrays. A pair
of quote flags applies to bid then ask. Preserve zero prices and blank
exchange codes. A trade may have a reporting facility `f` (including a
space) and an update `u`. Exclude canceled trades and the
invalidated original (`incorrect`). Count its replacement (`corrected`)
only once. `UnknownUpdate` preserves future codes. Latest trades can
exclude odd lots and other prints that do not update bar prices.

Snapshots can omit any of `latestTrade`, `latestQuote`, `minuteBar`,
`dailyBar` and `prevDailyBar`. The single response also permits `symbol`
and `currency`. Those two fields are read only on the single route.
Within one snapshot, an empty object is valid and extra fields are
ignored. Recognized fields must match their schema and cannot be null.

On the multi-symbol route the outer object is a bare symbol map.
The decoder rejects an outer object that parses as a nonempty set
of snapshot components. This check is a heuristic. Otherwise every
outer key is treated as a symbol and its value must be an object
with decodable components. A scalar metadata entry fails. An extra
wrapper like `{"snapshots":{"AAPL":{}}}` can instead yield an empty
snapshot under the key `snapshots`. Check the returned keys against
the request and check which observations are actually present.

Auction dates use a four-digit year. A leap second must fall at the end
of a UTC month after applying any timezone offset. The pure checks do
not consult a calendar of announced leap seconds.

## Feeds and evidence

Select the feed explicitly to avoid account-dependent defaults. The
[Basic samples](BASIC-ACCESS.md#baseline-availability-checks)
from 27 December 2026 recorded HTTP 200 for all 18 paths using older
SIP auctions, tape C conditions and IEX elsewhere. These observations
establish sample access only. See the [access comparisons](BASIC-ACCESS.md#restricted-access).

| Operations | Selection and access |
| --- | --- |
| Auctions | Only `sip` (also the default). Use older history. |
| Other H and B | `iex` is available in real time. End Basic `sip` history at least 15 minutes ago. For overnight history select `boats`. Bars, quotes and trades are delayed by 15 minutes on Basic. Earlier samples covered older bars only. |
| L | Use `iex` on Basic. The schema lists `delayed_sip` (15 minutes). Only latest trades were sampled with it. Other delayed REST permissions remain unverified. The free plan lists derived `overnight` for latest bars, snapshots, real-time indicative latest quotes and 15-minute delayed latest trades. The earlier overnight observation covered latest trades only. Current `sip` requires a subscription, including snapshots. Direct BOATS latest trades, quotes and snapshots are listed under Algo Trader Plus. |
| Exchanges | Same selectors as L, default `sip`. A code can name different venues per feed. Metadata access does not imply price access. |
| Conditions | Choose `trade` or `quote` and tape A, B or C. Observation tapes can also include N and O. |

The BOATS and derived overnight data window is 8 p.m.–4 a.m. ET.
Keep a 15-minute margin on the end of Basic BOATS history.
The [overnight NMS extension](BASIC-ACCESS.md#overnight-stocks) covers
9 p.m.–4 a.m. ET and does not add ATS data to SIP.
See the [retail overnight feed guide](https://docs.alpaca.markets/us/docs/245-trading-for-trading-api).
The [Market Data FAQ](https://docs.alpaca.markets/us/docs/market-data-faq) limits OTC data to specially subscribed broker partners. Leave Bruce access unverified.

The [US Market Data OpenAPI](https://docs.alpaca.markets/openapi/market-data-api.json)
1.1 snapshot dated 28 December 2026 has SHA-256
`b5ff02e6cdb20dba3ebb9f7bc7ee71c4251e4413b9a8f808a47462e16ddaec2f`.
It matches the reference and the 18 v2 stock operations above. The
optional partner reporting header `End-User-Id` falls outside retail
Basic. International v3 and other asset families are separate contracts.
The [Client stock guide](https://hackage.haskell.org/package/alpaca-market-data-client-0.1.0.1/src/docs/US-STOCKS.md) maps all 18 operations
to `fetchStock` for HTTP and `replayStock` for offline replies. The
`fetchBars` convenience function still covers multi-symbol stock bars.

Each operation ID names a minimal request and response test in
[StockSpec](../test/StockSpec.hs) and a fully populated encoding test
in the [offline safety suite](../integration/Main.hs). The [verification
commands](../README.md#verify-the-package) run both, plus the separate
archive consumer. All new examples use synthetic data.

## When a historical bar is malformed

**Decision for Market Data API #2, 1 January 2027.** Keep strict decoding.
A consumer that asks for a volume total must be able to tell the difference
between an observed zero, an absent minute and a row that failed to decode.
Returning only the successful bars in an ordinary `StockPage` loses that
distinction. Even a well-formed page can contain gaps or a continuation.
Check the requested interval and symbols before treating it as complete.

[BatchSpec](../test/BatchSpec.hs) compares the public HTTP decoder with a
test-only diagnostic view inspired by [Lenient Aeson](https://www.bcardiff.com/writing/lenient-aeson/).
For an ascending one-minute request the first symbol has volumes 5, 0, 7
and the second has 5, 4, 7. Both paths agree on the six complete bars,
with a total of 28. Change the middle zero to null. The strict decoder
rejects the page. The diagnostic view retains the first symbol's rows
0 and 2, the entire other series and a problem at `KITE[1].v`.
The total would still be 28 if a caller silently dropped that row.
The test refuses to produce a total instead.

This experiment accepts only an isolated volume defect in a row whose
other required fields decode. Its reason is missing, null or invalid.
It never returns the offending value or parser message. A probe checks
the remaining fields without creating a replacement observation.
Positions are zero-based within each original array. A series with
problems is incomplete. An empty array has no rejected rows. Neither
proves full coverage. The example's three expected minutes per symbol
are a caller requirement for this fixture, not a rule that every market
minute has trades.

Broken syntax, duplicate JSON keys, unexpected symbol groups, conflicting
row identity, missing timestamps, repeated or descending timestamps and
invalid cursors stop the diagnostic experiment. These additional identity
and ordering checks belong to this caller. The public decoder checks
syntax, unique keys and the response schema. It does not certify that a
symbol or timestamp belongs to the caller's request. Bars have no enum
field. The independent trade update test preserves an unknown tag.

A bounded read retry can help a transient failure. Keep the same request,
including feed, time bounds and page token, and respect quota and retry
guidance. A deterministic schema error can recur unchanged. Stop and
investigate it. A general diagnostic API would need field-specific error
classification, explicit coverage across pages and aggregation rules.
The retained neighbours help investigation, but do not justify adding
that second public contract for this use case.

[SEC/EDGAR #45](https://github.com/black-belt-badger/sec-edgar-api/pull/46)
also kept diagnostics in tests. It must preserve alignment across columns
to keep an accession attached to the right filing. Here each bar is already
a record, but attribution still depends on the symbol, timestamp and page.
The two tests share a rule about preserving identity and reporting loss.
Their recovery checks differ enough to keep them local.
