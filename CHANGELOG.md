# Changes

## 0.1.0.1

Reject duplicate JSON object keys in REST and corporate-action SSE responses before decoding cursors or event IDs.

## 0.1.0.0

Initial standalone distribution of `alpaca-market-data-api`. Existing
Market Data and streaming imports are unchanged. Includes pure shared
contracts, synthetic fixtures, offline tests and an installed consumer
example for two-page stock history and authenticated stream replay.

All 18 US v2 stock GETs now have typed requests and responses. The full
history builders support date and timestamp bounds, symbol mapping and
currency. The original multi-symbol builders remain available. See the
[operation and feed guide](docs/US-STOCKS.md).

Added [19 REST contracts](docs/BASIC-REST.md) for crypto, options, news
and screeners. New history builders accept dates and timestamps and
decode family-specific rows. Existing builder signatures are unchanged.
News decoding now enforces required content, valid images and article
fields. Empty content and image lists remain valid.

Added [event contract pricing and discovery, corporate actions and
SSE replay](docs/EVENTS.md). The 12 new REST builders bring the Basic
inventory to 49. The corporate action stream handles all 16 variants,
inclusive replay and incremental UTF-8 framing. Applications supply
the transport and persist successful checkpoints.

Added [Basic WebSocket sessions](docs/WEBSOCKETS.md), stock imbalances,
Kalshi trades and quotes, crypto book updates and binary option timestamps.
The new session checks limits, separates unsolicited data, serializes
changes and reports gaps. Low-level replay remains available. Check
exhaustive matches for new constructors. Invalid symbols, duplicate keys,
malformed timestamps and inconsistent snapshots now fail validation.
