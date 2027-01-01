# Working on the Alpaca Market Data API

Follow the [Haskell working agreement v1](.agents/workflow-v1.md).
The [package verification guide](README.md#verify-the-package) covers the
offline suites, external consumer, source archive and optional live checks.

## Human decisions and agent reviews

Marek Dudek is the sole human maintainer and holds all approval authority.
Record his decision, scope and stopping point on the owning issue. Agents may
implement and verify work within those limits. Return to Marek if the scope,
risk or decision owner changes. Starting or resuming parked work, running
hosted CI, merging and publishing each require his authorization. A request
for a green draft PR ends at that draft. Live Market Data checks require
separate authorization as described in the package guide.

Independent reviewers supply technical evidence for Marek’s decision. In
the PR, link the owning issue and record the base, head, relevant pins,
reviewer and role, verdict, commands, findings and remaining gaps. When
separate contract and failure reviews are required, use distinct reviewers
on the same revision and inputs. Recheck affected evidence if either
changes. For a claim about a downstream caller, identify the API archive
tested and the behavior observed by the external consumer.

There are currently no delegated approvals. To delegate, Marek records a
dated decision on the owning issue naming the person, role, projects,
decisions granted, limits and decisions reserved to him. Link that decision
here. Record changes or withdrawals both here and on the issue.

The [public Market Data Demo ownership guidance](https://github.com/black-belt-badger/alpaca-market-data-demo/blob/989f59d1ab25b585c4be523a5fa8ddb006b95ebb/AGENTS.md#human-decisions-and-agent-reviews)
records the same approval boundaries for the downstream Demo.

## Haskell conventions

Use two spaces, explicit library exports and top-level signatures. Keep types on
record fields. Document public operations, constructors, selectors and unusual
instances where defined, including names re-exported by other modules. Give
examples with public imports. Record units, time zones, precision, defaults,
validation and errors where they affect the caller.

Keep contracts and state transitions pure. The Client owns connections and
retry timing. The Demo owns terminal output. Validate external input before
use, preserve typed failures and never log authentication bytes or cursors.
Describe the difference between selecting a feed and having access to it.

Run the locked package checks with forced Hpack and
`-Wmissing-signatures -Werror`. Render Haddock and Hoogle. Compare the public
surface against the base revision, including field and constructor docs that
the module coverage totals can miss. Compile examples outside the source tree
and test the installed caller with synthetic data.
