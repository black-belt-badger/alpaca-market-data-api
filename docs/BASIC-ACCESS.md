# Market Data Basic access

**1 January 2027 · Individual Trading API accounts.** Choose the feed
explicitly. For a current US stock quote on Basic, request `iex`. For
consolidated history, use `sip` with an explicit end at least 15 minutes
in the past. A successful IEX request says nothing about current SIP access.

The [plan table][plans] lists 200 historical calls per minute for Basic
stocks and options, 30 stock stream symbols and 200 option quote subscriptions.
Do not add the two request allowances together. Check the returned rate
headers. [Most users][stream] have one active connection per endpoint.
Broker partner plans have different limits.

## Overnight stocks

The [6 December 2026 exchange expansion][nms] extended the Basic
15-minute delayed SIP stream into the 9 p.m.–4 a.m. ET NMS session.
Real-time SIP requires Algo Trader Plus. SIP excludes alternative trading
systems (ATS). Its overnight exchange coverage does not include BOATS.
The launch guide describes separate feeds and gives no release date for
combined historical bars.

The [BOATS and derived overnight window][night] runs from 8 p.m. to
4 a.m. ET. For Basic history, set `feed=boats` and end the query at
least 15 minutes ago. For latest values and snapshots use `feed=overnight`.
The [latest quote description][night] specifies indicative real-time
prices. The [derived feed][derived] delays trades by 15 minutes and adjusts
them to the spread. The quote timing applies to REST latest quotes. WebSocket
quote characteristics and latency remain unverified.

## REST and SSE

The linked inventories list every path, builder and query. Counts below
are distinct GET paths. A sample means the dated check below succeeded
for selected inputs. It does not establish access to every variant.

| Inventory | Paths | Basic selection and limits | Source |
| --- | ---: | --- | --- |
| [Stock bars, trades and quotes](US-STOCKS.md), single and multiple | 6 | IEX covers one exchange. For SIP history apply the 15-minute cutoff. Use `boats` for [15-minute delayed historical bars, quotes and trades][night]. Only older bars were sampled. Do not assume current BOATS or Bruce access. OTC requires a special broker partner subscription. | [Stock FAQ][faq], [feed selectors][schema] |
| [Stock auctions](US-STOCKS.md), single and multiple | 2 | SIP only, use older history. No IEX substitute. | [Auction feed][schema], [SIP cutoff][faq] |
| [Latest bars, trades, quotes and snapshots](US-STOCKS.md), single and multiple | 8 | Current IEX. The schema accepts `delayed_sip` (15 minutes). Only latest trades were sampled with it. Basic access to other delayed REST variants is unverified. [Basic overnight][night] uses `overnight` for latest bars, snapshots, real-time indicative quotes and trades delayed by 15 minutes. Direct BOATS latest quotes, trades and snapshots are listed under Algo Trader Plus. Current SIP requires a subscription, including snapshots. OTC is restricted to specially subscribed broker partners. Bruce access is unverified here. | [Latest feeds][schema], [FAQ][faq] |
| [Stock exchanges and conditions](US-STOCKS.md) | 2 | Exchange codes use the latest feed set, default SIP. Conditions select tick type and tape. Metadata grants no quote access. | [Stock metadata][schema] |
| [Option bars and trades](BASIC-REST.md) | 2 | Use history ending at least 15 minutes ago. No feed switch on these routes. | [Options limits][plans], [queries][schema] |
| [Latest option quotes and trades, snapshots and chains](BASIC-REST.md) | 4 | Choose `indicative` for modified quotes and delayed trades. Official OPRA requires entitlement. | [Option feed][schema] |
| [Option conditions and exchanges](BASIC-REST.md) | 2 | Sampled metadata. No pricing feed selector. | [Option metadata][schema] |
| [Crypto bars, trades and quotes](BASIC-REST.md) | 3 | Historical crypto is the documented authentication exception. See locations below. | [Authentication][plans], [locations][schema] |
| [Crypto latest bars, trades, quotes, books and snapshots](BASIC-REST.md) | 5 | Authenticate. The anonymous history exception does not extend to latest data. | [Authentication][plans], [locations][schema] |
| [News](BASIC-REST.md) | 1 | Sampled article queries. Content availability and redistribution rights are separate. | [Historical news](https://docs.alpaca.markets/us/docs/historical-news-data) |
| [Most active stocks and movers](BASIC-REST.md) | 2 | Sampled rankings. A stock ranking derived from SIP does not grant a SIP stream. | [Screeners][schema] |
| [Event contract pricing and catalog](EVENTS.md) | 11 | Seven pricing paths for Kalshi and four catalog paths. Sampled requests only. | [Event contracts][schema] |
| [Corporate actions](EVENTS.md) | 1 | Sampled REST queries. Keep continuation filters fixed. | [Corporate actions][schema] |
| [Corporate actions SSE](EVENTS.md#alpacastreamingcorporateactions) | 1 stream | An authenticated handshake succeeded. Mutation delivery, replay retention and entitlement for every event remain unverified. | [Events endpoint][schema] |

## Crypto history

The schema lists `us`, `us-1`, `eu-1`, `us-2` and `bs-1` for crypto REST.
It describes the first three as Alpaca US, Kraken US and Kraken EU.
Leave service for the last two unverified. The December audit found
14 October 2025 as the start of historical quotes for `us-1` only.

## WebSockets

The [path and channel table](WEBSOCKETS.md#select-a-stream) records one
acknowledged channel on each of nine production paths. An acknowledgement
does not establish that a payload arrived. The test stream is separate.

| Stream | Selection | Source |
| --- | --- | --- |
| Stocks | `/v2/iex` is real time on one venue. `/v2/delayed_sip` trails by 15 minutes, including [overnight NMS, excluding ATS][nms]. `/v1beta1/overnight` is derived from BOATS. Quote timing and indicative status are unverified on this socket. The real-time indicative description covers REST latest quotes only. Its trades are delayed by 15 minutes and adjusted to the spread. Keep `/v2/sip` and `/v1beta1/boats` outside the Basic session. | [Stocks](https://docs.alpaca.markets/us/docs/real-time-stock-pricing-data), [derived feed](https://docs.alpaca.markets/us/docs/historical-stock-data-1), [plan][plans] |
| Options | `/v1beta1/indicative` uses MessagePack, modified quotes and delayed trades. No wildcard quotes. `/v1beta1/opra` is outside the Basic session. | [Options](https://docs.alpaca.markets/us/docs/real-time-option-data), [feed definitions][schema] |
| Crypto | Live market streams, with prior acknowledgements on `/v1beta3/crypto/{loc}` for `us`, `us-1` and `eu-1`. | [Crypto](https://docs.alpaca.markets/us/docs/real-time-crypto-pricing-data) |
| News | Real-time articles on `/v1beta1/news`. Prior acknowledgement only. | [News](https://docs.alpaca.markets/us/docs/streaming-real-time-news) |
| Event contracts | Real-time trades and quotes on `/v1/event_contracts/kalshi`. Prior acknowledgement for trades. | [Kalshi](https://docs.alpaca.markets/us/docs/real-time-event-contract-data) |
| Test | `/v2/test` with `FAKEPACA` exercises the protocol independently of market hours. | [Test stream][stream] |

## Restricted access

The [Trading API guide][night] confirms delayed BOATS quotes and trades alongside bars on the free plan. This extends the documented coverage of our earlier sample. We could not date the start of that BOATS access. The [delayed SIP expansion][nms] is the dated change to Basic coverage. The [US schema][schema]
is byte-identical to the 28 December [snapshot](US-STOCKS.md#feeds-and-evidence).
Its 64 paths comprise the 49 REST paths above, one SSE stream and 14 paths
outside this package. The latter are seven international stock paths, four
index paths, two fixed-income paths and one logo path.

All [v3 international stock feeds](https://docs.alpaca.markets/us/docs/real-time-stock-data-v3)
require subscriptions, including delayed London REST data. The REST selectors
are `delayed_xlon`, `euroctp`, `xetr`, `xhkg`, `xlon` and `xsau`.
[Index data](https://docs.alpaca.markets/us/docs/real-time-index-data) has
separate entitlements [per index][schema]. Fixed-income prices, quotes and logos
remain unverified. An unchanged schema alone cannot settle plan access.

## US product decisions

**1 January 2027 · All three products deferred.** The [US schema][schema]
lists these seven GET routes at `https://data.alpaca.markets` and lists
`https://data.sandbox.alpaca.markets` as its sandbox server. The host list
does not establish which products have sandbox data. No requests were made
to either host for this assessment. The seven v3 international routes have
a separate regional scope.

| Product | Routes under `/v1beta1/` | Decision and evidence needed |
| --- | --- | --- |
| Indices | `indices/values`, `indices/bars`, `indices/latest/values`, `indices/latest/bars` | **Defer.** [Subscriptions are per index](https://docs.alpaca.markets/us/docs/historical-index-data). Confirm one symbol such as SPX on an approved test account. An uncovered index returns HTTP 403. An options subscription does not establish access to its underlying index. |
| Fixed income | [`fixed_income/latest/prices`](https://docs.alpaca.markets/us/reference/fixedincomelatestprices), [`fixed_income/latest/quotes`](https://docs.alpaca.markets/us/reference/fixedincomelatestquotes) | **Defer.** [Broker partners](https://docs.alpaca.markets/us/docs/fixed-income) can offer Treasuries and corporate bonds. Basic rights to these data routes and sandbox coverage remain unverified. Confirm each operation separately for a test ISIN. Prices accept up to 1,000 ISINs, quotes up to 100 with an optional `trade_size` filter. |
| Logos | [`logos/{symbol}`](https://docs.alpaca.markets/us/reference/logos-5) | **Defer.** Confirm plan, test host and image rights. This returns PNG bytes. A successful response may be a placeholder by default. Request `placeholder=false` for a real-image check. The separate [Broker logo reference](https://docs.alpaca.markets/us/reference/get-v1beta1-logos-symbol) directs pricing questions to sales. Its hosts and terms cannot establish Market Data access. |

The [index stream](https://docs.alpaca.markets/us/docs/real-time-index-data)
uses `wss://stream.data.alpaca.markets/v1beta1/indices` and documents
`wss://stream.data.sandbox.alpaca.markets/v1beta1/indices` for Broker sandbox.
Use explicit symbols on the values or bar channels. Stream error 409 can
occur during authentication or subscription. Access and message delivery
remain unverified. The seven HTTP routes above do not establish streaming
support for fixed income or logos.

[Alpaca's redistribution guidance](https://alpaca.markets/support/redistribute-alpaca-api)
rules out redistributing API data. Keep index values, bond quotes and prices,
and logo images out of public fixtures. Use invented data and original test
images only. Obtain separate guidance on retention, derived examples and
image rights before handling provider samples. None of these contracts is
approved for implementation. On approval, open one issue per contract with
a synthetic success case and a refusal or missing-data case.

## Baseline availability checks

On 27 December 2026 the baseline audit recorded HTTP 200 on sampled inputs
for 49 REST paths and a corporate-actions SSE handshake. The 18 stock
samples used older SIP auctions, tape C conditions and IEX where applicable.
On 29 December the Hackage 0.1.0.0 Demo returned four bars over two pages
for both public BTC/USD history and Basic IEX. Release checks also observed
one test bar and one matched US crypto quote.

The January comparison used public documentation and offline tests only.
Run `stack test` and `bash scripts/check-external-consumer.sh` as described
in the [verification guide](../README.md#verify-the-package).
A plausible page under HTTP 403 must fail. An SSE refusal must not open
a stream. WebSocket error 409 means insufficient entitlement, while 406
indicates a connection limit. Neither silence nor a rejected request
justifies switching feeds without telling the caller.

## Restricted testing proposal

**1 January 2027 · Draft only.** No outreach, purchase, agreement, new
permissions or online checks are approved. Keep the [access issue](https://github.com/black-belt-badger/alpaca-market-data-api/issues/5)
open for the maintainer's decision. Check the [Basic matrix](#rest-and-sse),
[stream coverage](#websockets) and [dated observations](#baseline-availability-checks)
before requesting access. Acknowledgement alone does not verify delivery.

### Reproduce the baseline

With GHC 9.10.3, a prepared Cabal cache and a fresh local bin directory,
install the [published Demo](https://hackage.haskell.org/package/alpaca-market-data-demo-0.1.0.1).
The TLS constraint reproduces the cached offline build only. It does
not change the library bounds or prescribe a version for deployments.
Run without account settings. The default example reads synthetic bars
across two pages, then shows a disconnect with a missing minute. The
rehearsal checks 64 scenarios. Neither command establishes paid access.

```sh
cabal install --offline --constraint='tls == 2.7.3' alpaca-market-data-demo-0.1.0.1 --installdir="$PWD/bin" --install-method=copy
./bin/alpaca-market-data-demo --offline
./bin/alpaca-market-data-demo --rehearse
```

The [current WebSocket Client](https://github.com/black-belt-badger/alpaca-market-data-client/blob/037ccf78b1f84e7c4219436a84980d7a96885f5b/src/Alpaca/Client/Stream.hs#L460-L475)
uses the production host. The Basic session excludes SIP, OPRA and BOATS.
London and index sockets have no stream constructors here. The published
Demo cannot exercise these restricted paths. Before any such test, approve
a separate test transport or simulator and the necessary contracts. Keep
simulator results separate from provider delivery. Never substitute a
production address for an unavailable test environment.

### Draft for Alpaca support

Could you offer temporary, read-only, non-production access for compatibility
tests of a Haskell Market Data library? We would first like to check real-time
SIP, OPRA and direct BOATS. We propose a no-cost 72-hour window starting
at a mutually agreed UTC time, spanning US daytime and overnight sessions.
Please tell us which test hosts, delays, calendars, message formats, request
and connection limits, partner restrictions and agreements apply per feed.

The [option feed reference][schema] describes a real-time subscription
and signed OPRA agreement for the retail OPRA default, or an OPRA
subscription for a broker partner using partner credentials. Which
conditions apply to temporary REST and streaming tests? We cannot accept
terms or activate a subscription through this request. If an agreement is
required, could you provide an approved simulator instead?

| Priority feed | Proposed HTTP and WebSocket sample | Comparison |
| --- | --- | --- |
| SIP | AAPL, HTTP latest quote and minute bars with `feed=sip`, `/v2/sip` quotes | IEX is one venue. Delayed SIP trails by 15 minutes. |
| OPRA | One approved AAPL option contract, HTTP latest quote with `feed=opra`, `/v1beta1/opra` MessagePack quotes | Indicative quotes are modified and trades delayed. |
| BOATS | AAPL, HTTP latest quote and minute bars with `feed=boats`, `/v1beta1/boats` quotes | Older BOATS history and the derived overnight stream do not establish direct real-time access. |

For each stock bar sample, use the provider-confirmed active session and
explicit UTC bounds from five minutes ago through one minute ago. Require
a matching completed bar inside that window. Please confirm the expected
timestamp freshness for each latest and streaming sample. A status code,
empty or stale result, silence or acknowledgement alone cannot verify
delivery. Record these as inconclusive unless a denial is explicit.
Never substitute a default feed. For every sample require the agreed HTTP
success and response format or expected stream channel and message type.
Decode the payload and match the operation, feed, instrument or ISIN and
agreed freshness where applicable. Use the explicit request and confirmed
test context when payloads omit identifiers. For logos verify a valid PNG
and the agreed symbol with placeholders disabled. If identity cannot be
confirmed, or data are partial, malformed or mismatched, leave the result
unverified.

Are the following separate arrangements? We would only use samples and
operations you confirm are available for this purpose.

| Product | One proposed check per operation |
| --- | --- |
| Bruce ATS | AAPL minute bars and latest quote via HTTP with `feed=bruce`. Is any test socket available? |
| International | London `BT.A:XLON`, GET `/v3/stocks/xlon/latest/quotes` and the quotes channel on `/v3/stocks/xlon`. Can we compare with the separately subscribed 15-minute delayed REST path `/v3/stocks/delayed_xlon/latest/quotes`? |
| Index | SPX values and bars via HTTP, then `/v1beta1/indices` values. Is a per-index sandbox subscription available? |
| Fixed income | Latest price and quote via HTTP for one provider-selected US Treasury ISIN. Is each Broker-only? |
| Logos | AAPL PNG via HTTP with `placeholder=false`. What image-use restrictions apply? |
| OTC | Minute bars and latest quote via HTTP with `feed=otc` for one approved OTC symbol. Is this restricted to subscribed broker partners? |

Across all feeds, we propose at most 40 data GETs, at most four per minute,
and at most six WebSocket connections, one at a time, one symbol each,
for at most 60 seconds or 20 received messages each, whichever comes first.
No automatic retries, trading or account changes. We would stop on denial,
unexpected limits or expiry. Stricter provider limits take precedence.

We propose processing responses in memory only, without raw logs or stored
images, and discarding them immediately after each assertion. On completion,
denial, interruption, unexpected limits or expiry, close sockets and discard
all remaining samples, even if an assertion did not finish. Please confirm
how to terminate access early. May we keep
only a dated pass, denial or inconclusive result per operation and feed?
Please specify any retention and deletion requirements. Separately, may we
publish invented examples, synthetic fixtures and derived documentation?
We will not redistribute provider data. Where access is unavailable, could
you offer a simulator or authorized test fixtures and clarify their permitted
use? Please confirm automatic expiry, removal steps and any renewal process.

### Maintainer follow-up

Approval of the wording alone does not authorize contact. Before sending,
record the maintainer's explicit authorization for that text, recipient
and channel. Use [official support](https://alpaca.markets/support) or
the designated partnership channel only within that authorization. Keep credentials outside GitHub.
Record the date and decision for each feed and operation, usage and storage terms, UTC expiry and removal
or renewal instructions without identifying the account. Keep each unanswered
or declined row unverified. A grant requires a separate opt-in test plan.
On any exit stop all checks, close connections, remove temporary access and
verify deletion under the agreed terms. Do not renew automatically.

[nms]: https://docs.alpaca.markets/us/docs/nms-exchanges-235-overnight-dec-6-2026-faq
[derived]: https://docs.alpaca.markets/us/docs/historical-stock-data-1
[night]: https://docs.alpaca.markets/us/docs/245-trading-for-trading-api
[plans]: https://docs.alpaca.markets/us/docs/about-market-data-api
[faq]: https://docs.alpaca.markets/us/docs/market-data-faq
[schema]: https://docs.alpaca.markets/openapi/market-data-api.json
[stream]: https://docs.alpaca.markets/us/docs/streaming-market-data
