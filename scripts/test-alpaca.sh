#!/usr/bin/env bash
# Maintainer-only, read-only Market Data integration tests.
set -euo pipefail
cd "$(dirname "$0")/.."
if [[ ${ALPACA_MARKET_DATA_API_LIVE:-} != 1 ]]; then
  echo 'Live Market Data checks are disabled. See README.md for opt-in.' >&2
  exit 1
fi
exec stack test alpaca-market-data-api:test:alpaca-market-data-api-live \
  --flag alpaca-market-data-api:live-integration "$@"
