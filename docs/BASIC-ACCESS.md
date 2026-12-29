# Market Data Basic access

See Alpaca's [Market Data plans](https://docs.alpaca.markets/us/docs/about-market-data-api) and
[US Market Data OpenAPI](https://docs.alpaca.markets/openapi/market-data-api.json)
for provider scope and limits. Account entitlements can change.

## Baseline availability checks

The 27 December 2026 audit recorded HTTP 200 on sampled inputs for 49 REST
operations and a successful corporate-actions SSE handshake. It sampled all 18
stock routes using older SIP data for auctions, tape C for conditions and IEX
elsewhere. The audit established sample access. The synthetic suites exercise
the published request and payload contracts.

On 29 December 2026, the Hackage 0.1.0.0 Demo returned four bars over two pages
for both public BTC/USD history and Basic IEX. The original source archives
and the public Git baseline have identical file contents.

## Crypto history

The baseline audit identified 14 October 2025 as the historical quotes start
for the `us-1` selection. Location and historical availability can differ.
The documented unauthenticated exception covers historical crypto.

## WebSockets

The [stream table](WEBSOCKETS.md#select-a-stream) lists the tested offline
contracts and the channels acknowledged during the baseline probes. The
Hackage 0.1.0.0 release checks separately observed one FAKEPACA test bar and
one matched BTC/USD quote from the US crypto production stream.

## Restricted access

Current consolidated equity feeds and OPRA require the appropriate data
entitlement. International equities, indices, fixed income, logos and other
partner products can have separate access requirements.
