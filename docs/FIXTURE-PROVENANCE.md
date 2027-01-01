# Offline fixture provenance

All 19 files below were written independently for this package and are
distributed with its [BSD-3-Clause license](../LICENSE). No example payload,
market observation, article or session capture was imported. The schema
and protocol determine field names, message tags, codes and fixed words
such as `connected`. The identifiers, series, timestamps, cursors and
editorial text are invented. The dates in 2032 and the kite lab stories
are test inputs. The URLs under `.invalid` are never fetched.

## Historical JSON

Files under `test/fixtures/market-data/` exercise `MarketDataSpec`.

| File | How the input was constructed |
| --- | --- |
| stock-bars.json | One minute for ZKLT with a fractional VWAP and a nonterminal opaque cursor |
| stock-quotes.json | One bid, a blank venue and zero size on the opposite side, and a nine-digit fractional second |
| stock-trades.json | One numbered trade with an ordered list of conditions |
| crypto-bars.json | KIP/USD minute with fractional volume, count and continuation |
| crypto-quotes.json | Two fractional sizes with venues and conditions omitted |
| crypto-trades.json | KIP/USD and VEL/USD with opposite taker sides on one page |
| option-bars.json | Invented ZKLT put with a four-place VWAP |
| option-trades.json | Two fills of a fictional call with distinct case-sensitive condition codes |
| news.json | Original kite lab bulletin, a thumbnail, a null URL and a continuation |

## Stream frames

Files under `test/fixtures/streaming/` are hand-written JSON arrays except
for the two independently encoded binary frames.

| File | How the input was constructed | Test |
| --- | --- | --- |
| connected.json | Minimal success control with the required welcome literal | StreamingSpec |
| error.json | Protocol code 406 with a test-rig diagnostic | StreamingSpec |
| subscription.json | Invented symbols, a wildcard, empty channels and automatic correction and cancel channels | StreamingSpec |
| market-batch.json | Quote and bar for YQTR in the same frame | StreamingSpec |
| typed-stock.json | Ten events including a revision, paired correction IDs, a pause, price bands and an imbalance | EventsSpec |
| typed-crypto.json | Eight events with a large ID, exact fractions, reset and deletion levels and a future tag | EventsSpec |
| typed-news.json | Original relay story and short bulletin with a sparse record and unknown event | NewsStreamSpec |
| option-events.msgpack | Four hand-specified maps with synthetic contracts and nested extension fields | OptionStreamSpec |
| kalshi.json | Two invented kite trades, four-sided and sparse books, case-sensitive names and a future event | WebSocketSpec |
| indicative.msgpack | Three synthetic KITE events and an unsigned integer in a future event | WebSocketSpec |

The 224-byte indicative frame was assembled by hand with Python's
`struct.pack` for big-endian numbers, independently of the Haskell
codec. It uses a four-element array with two trades at 2.125 and an
intervening quote at 1.125 and 1.375. The timestamps use extension −1
with 32-bit seconds 2147483648, 64-bit seconds 4294967303 plus 987654321
nanoseconds and 96-bit seconds −1 plus 123456789 nanoseconds. A final
unknown map holds the maximum unsigned 64-bit value.

The 284-byte MessagePack array was assembled separately from the Haskell
codec with fixed-size array, map and string headers, positive fixints,
a boolean and big-endian binary64 prices. In wire order, its values are

```json
[
  {"T":"success","msg":"connected"},
  {"T":"t","S":"ZKLT320416C00035000","t":"2032-04-06T14:15:40.31507942Z","p":1.39,"s":8,"x":"P","c":"I","provider_future":{"revision":75}},
  {"T":"q","S":"RZVD320416P00070000","t":"2032-04-06T14:15:42.839001237Z","bp":4.23,"bs":66,"bx":"Q","ap":4.49,"as":21,"ax":"N","c":"B"},
  {"T":"future","S":"ZKLT320416C00035000","v":{"visible":true}}
]
```

## Inline inputs

`WebSocketSpec` uses literal controls, malformed frames, book changes,
a stock cancellation error and two versions of an invented wind article.
The separate `app/Streams.hs` consumer uses WK, UP/USD, FAKEPACA,
a lab story, Wind-A and a fictional WIND option with a hand-encoded
timestamp. Binary controls and expected fields are written directly as
byte strings. No recorded market or authentication traffic is included.

`EventContractsSpec` uses invented kite markets, case-sensitive tags,
fractional contracts, complementary quotes and a leap-day settlement.
`CorporateActionsSpec` describes 16 fictional changes using K, W and L,
with separate expected values for REST numbers and stream strings.
Its update and deletion sequence uses synthetic UUIDs and ULIDs,
including adjacent millisecond boundaries. The chunk tests split a
UTF-8 ticker and exercise damaged and partial messages. The installed
`app/EventRoutes.hs` consumer has separate Race-A and GLD-R data.
All these inputs were written independently under the package license
without copying provider examples or recording live responses.

`BasicSpec` builds synthetic REST responses with fractional prices, a
zero-trade bar, order book levels, contract codes, Greeks, empty article
text, invented URLs and rankings. It mutates individual fields to check
failure behavior. The independent consumer in `app/Basic.hs` uses RIG and
FLY, a partial book, option pages, a lab bulletin and fictional rankings.
No live data or provider examples supplied the values in either module.

The offline consumer constructs its own ZKLT pages with trade counts
and volume-weighted prices (12 at 30.784 and 17 at 32.125), opaque cursor, dummy
authentication values, controls, subscription snapshots, minute bar and
failure cases in memory. The IEX control quotes the volume of the same
ZKLT bar and the separate error 409 uses the invented message `denied`.
Its stock route checks use separate invented rows and code maps.
`StockSpec` constructs independent JSON with a fictional
OLD to KITE rename, extreme integer fields, fine price differences, tape
and facility codes, updates, auction days and sparse snapshots. The offline
integration harness uses invented symbols and an opaque token to test URL
encoding. The test modules also use small local literals for
requests, errors, empty and malformed responses, session transitions,
message batches and binary edge cases. They use illustrative symbols and
dummy strings. QuickCheck generates tokens, errors and decimal inputs.
No test needs external data to replay these fixtures. These checks cover
only the represented contracts.

## File hashes

SHA-256 paths are relative to the package root.

```text
2c42cd04f9dd63e1a976ef56fb01617afdb07723dcd8d22be72e63aac5fda090  test/fixtures/market-data/crypto-bars.json
453db82285f6615e7f735b10edce8d8efd2eb077059cb19a76d6f51b376432b9  test/fixtures/market-data/crypto-quotes.json
9b1208ce096276520149ade19d2bdac815a4fb71615710dc030e2f0857a5b680  test/fixtures/market-data/crypto-trades.json
af6529c1c2d0082d2d6edbb061263b7fc1ca938a6ecec3e4954abb28a19b404f  test/fixtures/market-data/news.json
28f16661e6dc2bfb475fe3cf523d8caf96d3e2e8882f191a5b09461c57a8d011  test/fixtures/market-data/option-bars.json
9073c2aba683c87e091261451de397f62e1ff2458e5bc784201f49eaa9a0e0af  test/fixtures/market-data/option-trades.json
833e7046efc56ac8043e4bc383bfed41da9730cf179b48ac82b1aee8699142c4  test/fixtures/market-data/stock-bars.json
86bb0a5e924396289325457ee51d49e7c0a74a3bc0d23a8f794c322ba0617711  test/fixtures/market-data/stock-quotes.json
ff4160df8eb2122bc1ecf0ba4b21290d9b358a3e9fa856ac8617c9b35b54c986  test/fixtures/market-data/stock-trades.json
3131e7420cf9eab300fc6de2bede581842ab76abdc60618408b9c305c975a390  test/fixtures/streaming/indicative.msgpack
105d9ec27459eb6b257155875fc48d4f6546b6df3ddd28446386c247730b5e77  test/fixtures/streaming/kalshi.json
f3d309096cdf68bcc41974a0af5aca485c1c12bf19bee5f96eb36412a26b4d55  test/fixtures/streaming/connected.json
da026f499655c1c21ffa8c7bd2f08fa1d4b2c351204e006c1d8e863c32582213  test/fixtures/streaming/error.json
e250d51e252afb10cb87c61fb1158a22d619fa3e04476ac1da37ebce18803ff1  test/fixtures/streaming/market-batch.json
7672a150ba96f96fd97358e0b4910a0fd1606d1daeb7c94fcd83ad501ff0ab67  test/fixtures/streaming/option-events.msgpack
7ce591977f077ac775bc659c40aa0c16cbce255456164cea6c939ba1449e12c1  test/fixtures/streaming/subscription.json
93d618d719b32d1410f75a7a89f982dbd1f928d59d296a7b57ec097d6baa65e6  test/fixtures/streaming/typed-crypto.json
9dcd98b724b0d21e5594b01dde44ecb1707b57b612582aad661aff672b8829a1  test/fixtures/streaming/typed-news.json
2feda595c66d4e8cc66feb9515a38c4da068b309f064be7f9c5b47c994155223  test/fixtures/streaming/typed-stock.json
```

[BatchSpec](../test/BatchSpec.hs) constructs two invented one-minute stock
series for KITE and WIND on 5 January 2032. Volumes, prices, timestamps,
the cursor, malformed fields and the unknown update tag are synthetic.
