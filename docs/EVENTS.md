# Event contracts and corporate actions

The [installed example](../examples/offline-consumer/app/EventRoutes.hs)
uses all 12 REST builders, reads a corporate action and applies a streamed
update once, even after redelivery. Run it with the
[offline package checks](../README.md#verify-the-package).

## REST inventory

Use `restBaseUrl MarketProduction` (`https://data.alpaca.markets`) or
`restBaseUrl MarketSandbox` (`https://data.sandbox.alpaca.markets`)
from `Alpaca.MarketData.Common`. These are bodyless GETs. Supply
authentication and URL-encode each raw path segment and query value
once. Use `decodeHttpResponse` with status and bytes. Only 200 selects
the success type. Access to market data implies no trading authorization.

In the table, P means required `symbols` and `exchange`. H means P
plus required `start` and optional `end`, `limit`, `page_token` and
`sort`. D means optional `exchanges`, `symbols`, `categories`, `limit`
and `page_token`. The catalog uses the plural `exchanges`.

| Operation ID | Path | Public builder | Inputs | Success |
| --- | --- | --- | --- | --- |
| EventContractBars | `/v1/event_contracts/bars` | `eventContractBars` | H, required `timeframe` | `bars` map of arrays and cursor |
| EventContractQuotes | `/v1/event_contracts/quotes` | `eventContractQuotes` | H | `quotes` map of arrays and cursor |
| EventContractTrades | `/v1/event_contracts/trades` | `eventContractTrades` | H | `trades` map of arrays and cursor |
| EventContractLatestBars | `/v1/event_contracts/latest/bars` | `eventContractLatestBars` | P | `bars` map of objects |
| EventContractLatestQuotes | `/v1/event_contracts/latest/quotes` | `eventContractLatestQuotes` | P | `quotes` map of objects |
| EventContractLatestTrades | `/v1/event_contracts/latest/trades` | `eventContractLatestTrades` | P | `trades` map of objects |
| EventContractSnapshots | `/v1/event_contracts/snapshots` | `eventContractSnapshots` | P | `snapshots` map of sparse objects |
| ListEventContractCategories | `/v1/event_contracts/categories` | `listEventContractCategories` | `exchanges` | Bare map from category to tags |
| ListEventContractSeries | `/v1/event_contracts/series` | `listEventContractSeries` | D, `tags` | `series` array and cursor |
| ListEventContractEvents | `/v1/event_contracts/events` | `listEventContractEvents` | D, `series_symbols`, `has_open_contracts`, `include_contracts` | `events` array and cursor |
| ListEventContractContracts | `/v1/event_contracts/contracts` | `listEventContractContracts` | D, `status`, `event_symbols`, `series_symbols`, `settlement_ts_after` | `contracts` array and cursor |
| CorporateActions | `/v1/corporate-actions` | `corporateActions` | `symbols`, `cusips`, `types`, `region`, `start`, `end`, `data_quality` or `ids` alone, plus `limit`, `page_token` and `sort` | `corporate_actions` groups and cursor |

Paginated responses require `next_page_token`. Null ends traversal, an
empty string fails decoding and a nonempty token can accompany an empty
page. Use `nextEventPage`, `nextCatalogPage` or `nextActionPage` with
the original query. Retain the bar interval separately. Set fixed time
bounds for reproducible paging. The caller budgets requests and detects
token cycles.

## Alpaca.MarketData.EventContracts

* Pricing uses `Kalshi` (`exchange=kalshi`) and 1–1,000 case-sensitive
  symbols. Use `eventHistory` with an inclusive RFC 3339 start. The
  inclusive end defaults to now. Pages have 1–10,000 rows as the limit
  (default 1,000) across symbols, ordered by symbol then time. Supply a
  `Timeframe` for bars. Prices and fractional sizes are decimal strings.
  `Decimal` preserves their spelling and scale. Trades always carry the
  YES price, with the taker's side separately. Read both pairs of bids
  and asks, including zero values. Market timestamps retain nanoseconds.
  Unknown or unavailable symbols can be absent. Any of `latestTrade`,
  `latestQuote`, `minuteBar`, `dailyBar` or `prevDailyBar` can be absent.
* For discovery start with `defaultSeries`, `defaultEvents` or
  `defaultContracts`. Set a limit of 1–5,000 (default 100). Empty
  lists omit filters. Tags match exactly and case-sensitively. Any one
  selected tag can match, together with the other filters. Events use
  parent series categories. An event can lack a parent. Nested contracts
  are omitted by default. `Just []` distinguishes a present empty list.
  Filter contracts on lifecycle status, parent symbols and the RFC 3339
  settlement cutoff. A scalar result can be text and settlement value
  is a decimal string. Unknown contract types, statuses and unsupported
  venues fail decoding. Optional fields require their declared type if
  present.

## Alpaca.MarketData.CorporateActions

Use `defaultActionQuery` with `ByFilters` or `ByIds`. A nonempty
UUID list excludes all filters. REST defaults to `us`, today's processing
date for each inclusive date-only bound and `complete`. The limit is
1–1,000, default 100. Processing can lag. Already processed actions can
be incomplete even with `complete`. Select `all` to include early
incomplete actions too. Do not infer completeness from the query.
The operation's quality rules explicitly allow missing ex-dates and
CUSIPs despite the full row schemas. On REST those fields use `Maybe`,
so an incomplete action, its siblings and the page token remain usable.
An empty identifier stays distinct from a missing one. Other required
fields remain mandatory. A present but invalid date still fails decoding.

Each known REST group is an optional array with numeric amounts
(`Scientific`). The singular `actionName` is the `types` filter value,
and adding `s` gives the group name. Unknown groups stay separate in
`otherActionGroups`. The stream uses the same `ActionDetails` variants
with `Decimal` strings. The stream enforces its required ex-dates and
CUSIPs. Known wire dates must be valid calendar dates.
The shared payloads and individual row parsers live in
`Alpaca.MarketData.CorporateActions.Types`.
At least one capital gains rate must be present. Reorganizations can
carry multiple replacement securities.

## Alpaca.Streaming.CorporateActions

`subscribeToCorporateActionsEventsSSE` describes the separate
`SubscribeToCorporateActionsEventsSSE` GET to
`https://stream.data.alpaca.markets/v1beta1/events/corporate-actions`
(sandbox origin `https://stream.data.sandbox.alpaca.markets`).
Include the returned headers and supply credentials through your
transport. Start with `liveActions` for new events only. Set `streamTypes`
for the comma-separated `type` filter and `streamRegion` for `region`
(`all` by default, `us` or `non_us`). Both filters apply to historical
and live events.

The pinned mapping and enumeration specify 16 discriminators despite
the prose count of 15. Append `_corporateaction_event` to each stem,
using `equity_partial_call` for REST `partial_call`. The other stems
are `capital_gains_distribution`, `cash_dividend`, `cash_merger`,
`forward_split`, `name_change`, `redemption`, `reorganization`,
`reverse_split`, `rights_distribution`, `spin_off`, `stock_and_cash_merger`,
`stock_dividend`, `stock_merger`, `unit_split` and `worthless_removal`.

1. Choose `Since` (`since` and optional `until`) or `SinceId`
   (`since_id` and optional `until_id`). Supply the current time to
   reject future upper bounds. Both endpoints are inclusive.
   `Last-Event-Id` alone starts replay and overrides `since_id` if both
   are supplied. Do not combine a timestamp start with an ID header.
2. Check status and Content-Type with `openActionStream`. Feed arbitrary
   byte chunks to `feedSSE`. It buffers incomplete UTF-8 lines, handles
   comments, BOM, CR, LF and CRLF, and joins multiple data lines.
   Use `decodeActionRecord` for each complete record in order. It accepts
   an object or an ordered array. Unknown types and malformed known events
   fail the record. Stop on errors. `finishSSE` flags truncated data at
   EOF. The transport must bound input and handle cancellation.
   Log the failure category without the raw record. Its printed form
   can expose the SSE ID and a JSON cursor even when decoding fails.
3. Match `Insert`, `Update` or `Delete`. `ca.id` identifies the action.
   `event_id` is a fresh uppercase ULID for each emission. Persist the
   checkpoint returned by `processEvent` together with each successful
   result, including within a batch. Keep the prior checkpoint on failure.
   A transport-level SSE `id` is independent of the JSON cursor.
4. Use `resumeSubscription` with the saved ID after a disconnect. For
   bounded timestamp replay this repeats the original time window.
   For ID replay it sets the reconnect header. `processEvent` skips
   emissions up to and including the saved checkpoint in the same
   ordered stream. Distinct increasing IDs can represent updates to
   the same action.
   Start a new checkpoint when switching selections. Before the first
   successful checkpoint, retain the original selection across a dropped
   connection, malformed record or callback failure. Switching to
   `liveActions` can skip history. Once a checkpoint exists, resuming
   unbounded `Since` replaces its time query with the inclusive
   `Last-Event-Id` header. A clean EOF alone cannot prove completion.
   Live-only without a checkpoint starts at new emissions on reconnect.
   An event lost before the first successful callback can remain missing.
5. Keep the original selection, even when resuming by ID. The pure
   decoder and fold do not receive that selection. Check every fresh
   event against the requested region, types and effective replay bounds.
   Validate a restored timestamp selection before converting it to ID
   replay. Check the original time bounds even when the resumed request
   omits them. For ID replay, an explicit `Last-Event-Id` replaces
   `since_id` as the inclusive lower bound, even if earlier. Still check
   the inclusive `until_id` when supplied. Reject mismatches without moving the checkpoint.
   The Client checks fresh emissions before delivery using typed times.
   Fractions truncate after twelve digits. An emission just beyond an
   inclusive upper bound can compare equal to it, even at a whole second.
   For an exact check, validate the original JSON time before decoding.
   The Client callback receives the truncated time.
   A synchronous callback failure or malformed record returns to the
   caller. Asynchronous cancellation propagates without an action result
   and can interrupt between an external write and a checkpoint update.
   Restart from durable application state and make repeated effects safe.

For bounded replay the Client recognizes the terminal ID or a complete
length-delimited or chunked HTTP response with clean SSE framing.
An ambiguous socket EOF is a gap. Retain the last successful checkpoint.
Do not rely on redelivery of an expired event. Redact raw `EventId`
values even inside printed subscriptions, requests and action events.
See [the replay types](../src/Alpaca/Streaming/CorporateActions.hs).

## Offline evidence and scope

The [US Market Data OpenAPI](https://docs.alpaca.markets/openapi/market-data-api.json)
1.1 snapshot dated 28 December 2026 has SHA-256
`b5ff02e6cdb20dba3ebb9f7bc7ee71c4251e4413b9a8f808a47462e16ddaec2f`.
The [27 December Basic audit](BASIC-ACCESS.md#baseline-availability-checks)
recorded HTTP 200 on the listed production REST selections and a
successful SSE handshake. Live payload framing, replay retention and
sandbox access remain unverified. The [Client events guide](https://hackage.haskell.org/package/alpaca-market-data-client-0.1.0.1/src/docs/EVENTS.md)
shows how to execute the REST operations with `fetchEvent` and open
corporate-actions SSE with `streamCorporateActions`.

[Pricing and discovery tests](../test/EventContractsSpec.hs) and
[corporate action tests](../test/CorporateActionsSpec.hs) use
[synthetic inputs](FIXTURE-PROVENANCE.md). The [offline safety suite](../integration/Main.hs)
checks populated REST queries and URL escaping.
