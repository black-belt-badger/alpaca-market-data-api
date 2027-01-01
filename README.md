# alpaca-market-data-api

Use this pure Haskell library to build Alpaca Market Data requests, decode
responses and replay stream messages. Supply your own transport.
The library does no network I/O and reads no environment variables.

## Run the offline example

With Stack 3.11.1, GHC 9.10.3 and the locked LTS 24.67 dependencies, run
the following from the package root. Stack can fetch missing build inputs.

```sh
bash scripts/check-external-consumer.sh
```

The script unpacks a source distribution and builds the
[separate application](#packaged-consumer-examples) from it.
It runs the installed executable in an empty directory with an empty
environment. The expected output is

```text
PASS: alpaca-market-data-api offline, 2 IEX pages, authenticated subscription, minute bar, reconnect acknowledged
```

All inputs are synthetic. The application exits unsuccessfully on a
mismatched request, response or session transition.

1. Build a multi-symbol endpoint with `stockBars` and decode the first page
   with `decodeHttpResponse`. Keep the feed, timeframe and adjustments fixed.
   Use `nextMarketPage` to change only the opaque token. Even an empty page
   can have a continuation. The example verifies both bars and the terminal
   page, and rejects HTTP 403 and malformed JSON.
2. Exercise all [18 US stock REST contracts](#packaged-guides) with
   synthetic pages, latest observations, snapshots and code maps.
3. Use the [19 Basic REST contracts](#packaged-consumer-examples)
   to read crypto books, resume an option chain, decode news and check
   rankings. All examples use independent synthetic responses.
4. [Discover and price event contracts](#packaged-consumer-examples),
   read a redemption and process a corporate action update. Replaying
   the inclusive boundary leaves the processed count unchanged.
5. Decode a welcome, encode a dummy authentication request and require
   `SessionReady`. Derive the IEX bars command with
   `pendingSubscriptionMessages`. Apply the full acknowledgement and check
   `subscriptionsConverged` before decoding the next typed minute bar.
   In `iexMinuteBar`, changing only the volume from `307` to `"307"`
   keeps the JSON envelope valid but must fail typed decoding. A synthetic
   WebSocket error 409 decodes as a control reporting insufficient
   entitlement. Neither replay establishes live access.
6. After disconnect, `resetOnDisconnect` clears the active subscriptions.
   Authenticate again and wait for a fresh acknowledgement. The application
   still owns recovery of any missing data.

7. [Replay every Basic path and FAKEPACA](#packaged-consumer-examples)
   through the pure session, including binary indicative options. Check
   a nanosecond timestamp and reject a quoted Kalshi price.

## Public contracts

- `Alpaca.MarketData.Stocks` covers single and multi-symbol US v2 history,
  auctions, latest values, snapshots and metadata. Start with
  `defaultStockHistory` or `defaultLatestOptions` and select a feed.
- `Alpaca.MarketData.Common` supplies query validation, pagination and
  `defaultHistory`. See [crypto, options, news and screeners](#packaged-guides)
  for the `Crypto`, `Options`, `News` and `Screener` modules, filters,
  response variants and access limits.
- `Alpaca.MarketData.EventContracts` and `Alpaca.MarketData.CorporateActions`
  cover [12 REST operations and the separate SSE contract](#packaged-guides).
  Use `Alpaca.Streaming.CorporateActions` for incremental framing,
  mutation decoding and replay checkpoints.
- `Alpaca.Streaming.WebSocket` drives [Basic WebSocket sessions](#packaged-guides).
  `Alpaca.Streaming.MarketData` and `Alpaca.Streaming.Session` describe feeds,
  commands and session state. `Events` and `News` decode typed JSON frames.
  `Options` provides binary MessagePack contracts.
- `Alpaca.Endpoint`, `Alpaca.Models` and `Alpaca.Decimal` supply shared endpoint,
  error, pagination and decimal helpers.

This independent package covers the frozen US Basic operation inventory. See the
[fixture record](#packaged-guides) for the scope of offline replay and its limits.

## Verify the package

See the [Haskell conventions](AGENTS.md#haskell-conventions) before changing public contracts.

Before proposing a change, read [Human decisions and agent reviews](AGENTS.md#human-decisions-and-agent-reviews)
and the [Haskell working agreement v1](.agents/workflow-v1.md).

Hpack 0.39.6 (bundled with the pinned Stack version) generates
`alpaca-market-data-api.cabal` from `package.yaml`. Keep both files in sync.

```sh
stack --system-ghc --no-install-ghc --lock-file=error-on-write clean
stack --system-ghc --no-install-ghc --lock-file=error-on-write --hpack-force test --ghc-options='-Wmissing-signatures -Werror'
stack --system-ghc --no-install-ghc --lock-file=error-on-write haddock --no-haddock-deps
cabal check
stack --system-ghc --no-install-ghc --lock-file=error-on-write sdist --test-tarball
bash scripts/check-external-consumer.sh
```

To compile the optional integration suite and check request construction
without opening a connection or reading credentials, use

```sh
stack --system-ghc --no-install-ghc --lock-file=error-on-write test alpaca-market-data-api:test:alpaca-market-data-api-live \
  --flag alpaca-market-data-api:live-integration \
  --test-arguments=--safety-only --ghc-options='-Wmissing-signatures -Werror'
```

Live checks are disabled by default. Only an authorized maintainer should
set `ALPACA_MARKET_DATA_API_LIVE=1` and run `bash scripts/test-alpaca.sh`.
It sends bodyless HTTPS GETs to `data.alpaca.markets` with redirects disabled.
The crypto checks can run without keys. Supply both `APCA_API_KEY_ID` and
`APCA_API_SECRET_KEY` or neither. IEX and news checks require the pair.
The option check also needs `ALPACA_MARKET_DATA_API_OPTION_SYMBOL`.
Missing prerequisites, entitlement refusals on conditional checks and
rate limits can leave checks pending.

## Files in the source distribution

On Hackage, open **Downloads → browse** to view the files at the paths below.
The same paths are available in the unpacked source archive.

### Packaged consumer examples

- `examples/offline-consumer/app/Basic.hs`
- `examples/offline-consumer/app/EventRoutes.hs`
- `examples/offline-consumer/app/Main.hs`
- `examples/offline-consumer/app/Streams.hs`

### Packaged guides

- `docs/BASIC-REST.md`
- `docs/EVENTS.md`
- `docs/FIXTURE-PROVENANCE.md`
- `docs/US-STOCKS.md`
- `docs/WEBSOCKETS.md`

### Python guard

CI checks the Git index and freshly built Cabal and Stack source distributions
against the empty policy in `.python-guard.jsonl`. From a clean checkout, set
`BASE` to the full target commit and `OUT` to a fresh absolute output directory.

```sh
cabal sdist --output-directory "$OUT/cabal"
stack --system-ghc --no-install-ghc --lock-file=error-on-write sdist . --tar-dir "$OUT/stack"
archive=alpaca-market-data-api-0.1.0.1.tar.gz
bash scripts/check-python.sh "$BASE" "$OUT/cabal/$archive" "$OUT/stack/$archive"
```
