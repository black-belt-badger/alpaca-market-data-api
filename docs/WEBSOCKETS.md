# Replay Basic WebSocket sessions

Use `Alpaca.Streaming.WebSocket` with `Alpaca.Streaming.MarketData`.
[Streams.hs](../examples/offline-consumer/app/Streams.hs) is a complete
installed caller. Run `bash scripts/check-external-consumer.sh` for its
independent replays on all ten paths. The executable keeps the original
PASS line and exits unsuccessfully if any replay fails.

## Select a stream

Use `streamUrl Production feed` on `wss://stream.data.alpaca.markets`.
Pass the pair from `contentType feed` to the handshake. The table maps
each supported path to its entire **offline** contract. The last column
lists the one channel acknowledged per production path in the
[baseline inventory](BASIC-ACCESS.md#websockets).
Live delivery and actual entitlement for individual pairs remain unverified
by this package. [Overnight exchange data](BASIC-ACCESS.md#overnight-stocks)
on delayed SIP covers 9 p.m.–4 a.m. ET and excludes ATS data.
The separate BOATS-derived feed runs from 8 p.m. to 4 a.m. ET.
The [real-time indicative description](https://docs.alpaca.markets/us/docs/245-trading-for-trading-api)
applies to REST latest quotes. On this socket, the quote subscription was
acknowledged. Quote characteristics and timing remain unverified.
The [historical feed description](https://docs.alpaca.markets/us/docs/historical-stock-data-1)
describes a 15-minute delay and spread adjustment for derived overnight
trades. Neither behavior was verified on the socket.
Silence cannot establish a feed restriction.

| Feed | Production path | Channel group | Baseline acknowledgement |
| --- | --- | --- | --- |
| `StockIex` | `/v2/iex` | Stock | bars |
| `StockDelayedSip` | `/v2/delayed_sip` | Stock | bars |
| `StockOvernight` | `/v1beta1/overnight` | Stock | quotes |
| `CryptoUs` | `/v1beta3/crypto/us` | Crypto | bars |
| `CryptoUs1` | `/v1beta3/crypto/us-1` | Crypto | bars |
| `CryptoEu1` | `/v1beta3/crypto/eu-1` | Crypto | bars |
| `OptionIndicative` | `/v1beta1/indicative` | Options | quotes |
| `StreamNews` | `/v1beta1/news` | News | news |
| `StreamKalshi` | `/v1/event_contracts/kalshi` | Event contracts | trades |

`StreamTest` uses `/v2/test` separately with `FAKEPACA`. Both this
endpoint and Kalshi reject `Sandbox`. The plan-independent builders
retain SIP, BOATS and OPRA, which `newSession` excludes from Basic.

## Follow one connection

1. Call `newSession StockIex [(Trades, ["WK"]), (Imbalances, ["WK"])]`
   with `OverloadedStrings` enabled. A typed channel is an explicit key.
   The Basic budget is 30 distinct stock symbols across channels on this
   connection, without wildcards. The option limit is 200 quote symbols,
   with no wildcard quotes. It does not cap trades. Use `[]` for no
   channels. Each specified channel needs distinct nonempty symbols.
   Use `"*"` alone where permitted, for example to follow all news.
2. Feed each complete message to `receiveFrame elapsed frame state`.
   Use `JsonFrame` for JSON and `MessagePackFrame` for indicative options.
   After `Connected`, call `authenticate elapsed key secret state` once.
   Send its returned frame without logging it. Use the returned state
   for the reply. The application measures elapsed seconds from opening
   the connection. Enforce the 10-second authentication deadline even
   during silence with `authenticationTimedOut` and `sessionPhase`.
3. After `Authenticated`, call `nextSubscription`. Send the one returned
   command, keep its new state and handle intervening data until a
   snapshot, refusal or disconnect. After `Acknowledged`, check
   `converged`, or call `nextSubscription` again. `Right Nothing` by
   itself can also mean waiting or blocked. `subscriptions` exposes both
   `desiredSubscriptions` and the last `acknowledgedSubscriptions`.
   Each snapshot replaces the full active set. Missing keys mean empty.
   Order is immaterial. Automatic keys, if present, must match the trades
   set on stocks. Future channel arrays are retained without commanding
   them. An unexpected or partial snapshot fails the transition.
4. Replace intent with `setSubscriptions` at any time. The outstanding
   command stays pending until a matching snapshot, refusal or
   disconnect. For a switch from WK
   to UP, remove WK, confirm removal, then add UP. An `UpdateRejected`
   (400, 405, 410, 413 or 414 during an update) clears the pending
   command without a snapshot and preserves the last
   confirmed set. Inspect `updateRejection`. The block on changes survives
   reconnection until a successful call to `setSubscriptions`.
   A `SessionFailed` terminates this connection.
   `classifyProtocolError` and `retryDisposition` distinguish credentials,
   entitlement, limits, timeout, slow readers and provider errors.
   Inspect `SessionEvent` even on `Right`. Discard a connection on `Left`.
5. On a drop, including during an update, use `disconnect`. Surface
   `PossibleGap`, retire the old reader, and discard affected books.
   If a new connection is appropriate, start its elapsed time at zero,
   authenticate again and request only current intent. A fresh snapshot
   cannot fill a gap. Reconcile history using the same feed where
   available. The application controls timeouts, retries, cancellation,
   backpressure and connection budgets. Many accounts allow only one
   connection per user per endpoint. Never retry rejected credentials or
   entitlements automatically. For a stock rename, subscribe to the
   new ticker. Historical mapping can lag the change. Check coverage
   under both names and keep the gap visible until reconciled.

The session requires one control per message or a nonempty data batch.
Malformed known events reject the entire batch. Duplicate object keys
fail decoding. The JSON decoder caps the absolute value of an explicit
numeric exponent at 10,000 to prevent integer wraparound. Unknown tags are
`UnknownEvent`. A known payload is `Matched` if its channel in the
last confirmed snapshot contains a wildcard or a matching symbol. `Unsolicited` includes data arriving
before the first snapshot or for a different symbol. A pending removal
still uses the old snapshot. For news any listed symbol can match and a
wildcard includes stories without symbols. The application reassembles
fragments, bounds messages and owns delivery. Low-level replay functions
keep supporting mixed control/data arrays. They do not enforce handshake
order, the Basic budgets or the negotiated transport.

## Decode by feed and tag

- [Stocks](https://docs.alpaca.markets/us/docs/real-time-stock-pricing-data)
  use `trades/t`, `quotes/q`, `bars/b`, `dailyBars/d`, `updatedBars/u`,
  `statuses/s`, `lulds/l` and `imbalances/i`. Running daily bars and
  late revisions to earlier minutes have different `BarKind` values.
  `corrections/c` carries both trade identities. `cancelErrors/x` uses
  `C` for cancellation and `E` for trade error. Both arrive automatically
  with trades. The test stream selects only trades, quotes and minute bars.
  It retains stock decoding, including automatic messages for trades.
- [Crypto](https://docs.alpaca.markets/us/docs/real-time-crypto-pricing-data)
  uses `trades/t`, `quotes/q`, the same three bar channels and
  `orderbooks/o`. Keep fractional sizes and volume. A zero-trade bar
  can reflect quote midpoints. Pass `Nothing` to `applyOrderbook` at
  startup and after a gap, waiting for `r=true`. Keep a separate book
  per feed and symbol. Each level replaces its size, zero deletes and a
  reset replaces both sides. A reset before the first acknowledgement
  can be unsolicited. If discarded, a later matched delta cannot initialize
  the book. Wait for a new reset or make an explicit resubscription
  decision. Discard old levels on acknowledged removal too. A re-added
  symbol needs a fresh reset, even on the same connection. Repeating
  the same intent can be a no-op. Remove the subscription, wait for
  its acknowledgement, then add it back and await confirmation, or
  reconnect. If the replacement reset is also early and discarded,
  report the gap. Keep the book uninitialized until a usable reset.
  A wildcard covers every pair. Removing a named pair cannot override
  it. Remove the wildcard and await confirmation, invalidating all its
  books, before restoring it or subscribing to explicit pairs. A fresh
  connection also requires fresh books.
  To stage an early reset, first confirm any required removal. Start
  staging only after sending the command that adds book coverage for
  the pair. Keep the reset and consecutive deltas in wire order, isolated
  by connection, feed and symbol. Bound time, message count and bytes.
  Publish only when the acknowledgement for that addition confirms
  coverage of the pair and intent is unchanged. An early frame alone
  cannot identify the command. Discard staging and report a gap on
  uncertain attribution, refusal, mismatch, changed intent, invalid
  data, overflow or disconnect.
- [Options](https://docs.alpaca.markets/us/docs/real-time-option-data)
  use `trades/t` and `quotes/q`. Send `Content-Type: application/msgpack`.
  Both directions, including authentication and controls, are binary.
  `decodeOptionFrame` accepts RFC 3339 strings with up to nine fractional
  digits or [MessagePack Timestamp](https://github.com/msgpack/msgpack/blob/master/spec.md#timestamp-extension-type)
  extension −1 in `t`. The 32-bit form uses unsigned seconds, 64-bit packs
  30 nanosecond bits above 34 seconds bits and 96-bit uses nanoseconds
  followed by signed seconds. Extension values become UTC strings in the
  parsed object. Timestamp extensions and known trade and quote time
  strings require UTC years 0000–9999 after conversion. Unknown tags
  retain string fields without the typed timestamp or precision checks. Invalid nanos, other extension
  types, non-finite floats, binary blobs, duplicate keys, nesting deeper
  than 64 and trailing bytes fail. Floats retain their decimal round-trip
  value, not their wire bits. Actual indicative timestamp representation
  still needs a separately authorized event check by the maintainer.
- [News](https://docs.alpaca.markets/us/docs/streaming-real-time-news)
  uses `news/n`. Group revisions by article ID. The typed update time
  truncates fractions after twelve digits, so two revisions can share
  the same typed key. Compare the original timestamp text and payload
  in the parsed event before discarding duplicates. Article content can
  be empty or HTML. Treat it as untrusted text.
- [Kalshi](https://docs.alpaca.markets/us/docs/real-time-event-contract-data)
  uses `trades/t` and `quotes/q`, without bars. Keep contract symbols
  opaque and case-sensitive. `kalshiYesPrice` is the YES price even for
  a NO taker. Stream prices and fractional quantities are numbers. The
  REST interface uses decimal strings. Read all four YES/NO bid/ask
  pairs independently. A zero price and zero size indicate no order.

Use `Events.decodeTypedFrame` for stock, test, crypto and Kalshi,
`News.decodeNewsFrame` for articles and `Options.decodeOptionFrame`
for MessagePack option frames. Known and unknown data events retain
supported extra fields in the parsed value. Success and error controls
discard extra fields. Subscription controls decode each field other
than `T` as a channel array. Session notices expose typed results. See [the matrix tests](../test/WebSocketSpec.hs),
[fixture provenance](FIXTURE-PROVENANCE.md) and the
[protocol](https://docs.alpaca.markets/us/docs/streaming-market-data).
