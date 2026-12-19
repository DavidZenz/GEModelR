# Local release packet

Run from the development Git checkout, choosing one committed revision:

```sh
rtk node tools/release/prepare-release.cjs prepare --source-ref HEAD --output /tmp/GEModelR-release-packet --tag v0.3.0
rtk node tools/release/prepare-release.cjs verify --packet /tmp/GEModelR-release-packet
```

The selected commit must contain `Package: GEModelR`, a numeric DESCRIPTION
version, and `tools/ci/run-installed-release-smoke.R`. The intended tag must be
`v` followed by that version. The command does not create or publish the tag.
An existing local tag may name the selected commit; a different target fails.
Output must be outside the source repository and cannot overwrite nonempty
output. Invalid commands return stable `FAIL CODE` messages without raw paths.

`private/source/` contains the selected committed files, excluding working-tree
edits and untracked files. It is private audit material, never an upload area.
`private/support/` retains the executing preparation and scanner scripts.
`private/manifest.json` records their inventories and SHA-256 fingerprints.
The original Git commit object stays private in `private/support/source-commit.txt`.
`public/` contains only the same-revision standalone smoke, a tag-pinned
R-universe registry draft, an allowlisted public manifest, and release notes
when the selected commit contains a draft. The existing public-content scanner
checks this public artifact directory. It does not qualify a public Git tree
or reachable repository history.

Verification validates field allowlists before reporting identity, rejects linked
packet entries before reading them, and reconstructs Git blob/tree identities
against the retained commit object. `INVALID_MANIFEST`, `PACKET_SYMLINK`,
`PACKET_CONTENT_CHANGED`, and `SOURCE_IDENTITY_MISMATCH` distinguish these failures.
It compares the whole governed file set and content fingerprints;
timestamps do not enter its content identity. Never edit a prepared packet to
make it pass: prepare a new reviewed candidate after a source change.

`preparation_status=prepared` and `status=verified` establish local packet
integrity only. `publication_authorized=false`, `publication_readiness=unqualified`,
`public_source_commit=not_created`, and unexecuted `checks` stay explicit.
Missing draft notes remain `release_notes_status=unavailable`. No installation,
package qualification, signature, public source selection, or release is claimed.
The initial tag proposal is `annotated_unsigned`; no GPG setup is required.

## Freeze the proposed public source

The selected commit must contain `docs/release/public-source.json`, with
`schema_version: 1`, an `include` array of paths and an `exclude` array of
`{path, reason}` objects. Exactly one disposition is required for every tracked
path in the selected commit. Private planning/release/provenance paths cannot
be included, and package implementation plus notices cannot be silently dropped.

```sh
rtk node tools/release/prepare-release.cjs stage-public-source --packet /tmp/GEModelR-release-packet \
  --public-base /path/to/clean-public-checkout --public-parent FULL_VERIFIED_PUBLIC_MAIN_COMMIT
rtk node tools/release/prepare-release.cjs qualify --packet /tmp/GEModelR-release-packet --library /existing/supported-library
rtk node tools/release/prepare-release.cjs verify --packet /tmp/GEModelR-release-packet
rtk node tools/release/prepare-release.cjs verify --packet /tmp/GEModelR-release-packet --for-publication
```

For a repeat release, pass both the clean public checkout on `main` and its
independently verified full tip hash. Staging requires the published release
tags and a newer version. It imports the public parent and tags into an
isolated local repository without a remote. The new commit has exactly that
parent and the selected files and modes. The private inventory binds the
parent and tag objects. Verify checks them again and rejects unrelated refs.
Neither checkout is changed. No tag is created.

If the previous version reached public `main` without a release tag, also
pass `--prior-packet /path/to/retained-packet` when staging. Verify its
review digest against the previous publication record first. Staging requires
publication readiness and exact agreement on the parent commit, tree,
package version and previous tag objects. The new private inventory retains
the previous packet digest. All normal ancestry and increment checks apply.

Omitting both options is reserved for the first publication of an empty
repository. That mode produces a single root and cannot update GEModelR's
existing history.

Qualification first probes the already-installed Matrix floor without loading or
installing a package. It retains one offline canonical release-guard result from
a private local clone of the selected development commit. That clone is guard-only.
Clone setup ignores inherited global/system Git settings and templates. After
checkout, raw committed blobs replace any tracked EOL/ident conversions. The
actual guard/build file set, blob bytes and executable modes (where the platform
supports them) are checked immediately before the corresponding command. A Git
HEAD/tree identifier alone is not proof of the files consumed by that command.

When supported prerequisites exist, it builds solely from this verified checkout of
the frozen projected public commit, then scans, checks and installs the same
retained archive. `archive_source_commit` must equal `public_source_commit`, and
the retained archive must match its declared SHA-256. The archive check requires
zero exit status, errors and warnings. The shared
`tools/ci/assess-r-cmd-check.cjs` assessor permits only three explicitly reviewed
informational NOTEs: CRAN “New submission” alone, inability to verify external
clock time, and an installed size no greater than 12 MB with only a native-library
subdirectory no greater than 10 MB. Additional messages (including invalid URLs),
unknown notes, duplicate check sections and size regressions fail. The original
status, counts, note bodies, log SHA256 and assessor SHA256 remain in private
assessment evidence. This GitHub-source policy was explicitly approved by the
maintainer on 2026-10-27 and does not claim CRAN acceptance. Supported R4.3 logs
need not contain a standalone URL line.

URL disposition is separate evidence from a dedicated R tools URL check against
the same verified source. It is `passed`, `failed`, `unavailable`, `not_applicable`
(no URLs), or `not_run`; disabled checks, missing capabilities or failed probes
never imply a network pass. Raw URL results stay private. Publication requires a
successful explicit URL disposition as well as all package checks; failed or
unavailable URLs remain blocking even if a clean package can install locally.

An unsupported runtime completes local preparation with
`qualification_status=unavailable`, archive fields `not_built`, and untouched
`not_run` package steps. Failed attempted commands keep their real exits/logs in
`private/evidence/`. Local integrity verification can pass in this state;
`--for-publication` rejects it. Qualification is recorded once per packet: prepare
a new packet to make another attempt. The review digest is the final private
manifest's `content_sha256`, covering artifact identities and qualification state.

Subprocess-injected unit fixtures are always marked `evidence_kind=fixture` and
can never qualify a real packet. This flag is unavailable in the CLI. Publication
readiness requires actual supported runtime, successful canonical guard, exact
archive/scan/check/install/smoke evidence, and matching selected identities.
Even a ready packet retains `publication_authorized=false`: the separate concrete
maintainer approval remains mandatory. No command here pushes, publishes,
dispatches hosted work or changes external settings.

Git object databases are excluded from the ordinary file inventory, because they
contain local Git bookkeeping; their repositories and allowed reachable refs,
root commit, tree, selected blobs, and absence of remotes are checked separately.
The projected repository and private original clone never enter the public assets.

The standalone smoke is invoked in a fresh process with an already supported
isolated package library:

```sh
rtk proxy env GEModelR_TEST_LIBRARY=/tmp/release-library GEModelR_EXPECTED_VERSION=0.3.0 GEModelR_DISTRIBUTION_CHANNEL=local GEModelR_EXPECTED_SOURCE_COMMIT=FULL_COMMIT Rscript --vanilla /tmp/GEModelR-release-packet/public/run-installed-release-smoke.R
```

Use `local`, `github`, or `runiverse` as the channel. For GitHub, the caller must
first verify the tag-to-clone/source identity. For R-universe, installed
`RemoteSha` must equal the expected commit. Other channels record the commit as
`caller_attested_source`; that field alone is not installed source provenance.
The script requires both Matrix >=1.6-5 and the selected package's declared floor,
loads the selected installed namespace once, works from an unrelated temporary
directory, and asserts the finite expected solution `c(0, 6, 0)` within `1e-12`.
It does not load source code or discover GTAP inputs. Unsupported libraries fail
with a stable code and never become a numerical pass through a mock test.

Focused checks are `rtk node --test tools/release/prepare-release.test.cjs
tools/ci/check-public-content.test.cjs` and an R parse of the standalone runner.
The DESCRIPTION-only unsupported-runtime fixtures prove rejection before loading;
they are not evidence that an installed package completed the numerical smoke.

Source-only administrative tests are separate from installed-package checks.
The baseline regeneration/acceptance tools are deliberately excluded from the
archive installation, and benchmark preflight scripts require a source checkout.
Those tests skip explicitly in installed contexts; their assertions must also run
from the selected committed source in another fresh process, using the package
installed from the same archive:

```sh
rtk proxy Rscript --vanilla tools/ci/run-source-tool-tests.R /path/to/selected-source /path/to/archive-library
```

For a projected public repository, add `--public-source`. That mode requires a
Git history without private planning/release/provenance paths and runs the public
license, build-contract, and name-check groups. Development mode covers
historical baselines, benchmark preflight, identity records and provenance
inventory. The inventory tests need full development history and private
review tools. They stay in the source checkout and are excluded from the
package archive. Both modes also run the source-mode isolation regressions
against the installed namespace.

Use the same supported dependency library as qualification (via `R_LIBS` when
needed). This runner requires all selected groups to execute with zero skips,
checks the installed namespace path, and never loads/reloads source package code.
The source-archive workflow also runs it as a separate required step. The local
packet CLI does not record this additional test result; retain its log alongside
the packet evidence. Keep the raw result separate from the packet manifest and
from the installed suite's status. PDF/HTML checks need actual `qpdf` and `tidy`
executables, and Markdown checks need Pandoc on `PATH`.

## Development and publication history

Keep the current development checkout's `origin` and full history unchanged.
The canonical `git@github.com:DavidZenz/GEModelR.git` repository has
its own public history on `main`. Check the remote tip and release tags again
before any separately authorized fast-forward update. If they move, repeat
the rehearsal with a fresh checkout. Never merge development history or
force-push a replacement root. The registry file in the packet is a proposed
tag pin. The live registry currently builds `main`, so updating public `main`
can trigger distribution even before creating a tag.

The local qualification runner permits thirty minutes for the complete archive
check and five minutes for each other command. A timeout remains a real command
failure with its raw evidence retained.

## Check the registered package name

The published v3 evidence format uses `--patch-version`. For 0.3.0 the
permitted previous registration is exactly 0.2.0. The checks still require
the canonical repository, a single matching search result, the same owner
and the R-universe build at the current public `main` commit.

```sh
rtk Rscript --vanilla tools/check_name_availability.R --name GEModelR --check-kind release --authorized-repository DavidZenz/GEModelR --patch-version 0.3.0 --output /tmp/GEModelR-0.3.0-name-review.md
```

Keep the generated report private pending review. A successful lookup does
not supply the reviewer, approval date or authority to publish.

## Provenance proposal

Run the development-only generator from the repository root with full history
and clean runtime sources, approved ledger, key list and attribution records.
Choose a new private directory outside the checkout. The command creates it.

```sh
rtk Rscript --vanilla tools/release/propose-provenance.R --propose /tmp/GEModelR-proposal
rtk Rscript --vanilla tools/release/propose-provenance.R --verify /tmp/GEModelR-proposal
```

Verification recomputes the tables, checks each file and rejects extra files.
Keep decisions in a separate working copy. Review the following files together.

- `REVISIONS.csv` identifies the independently selected ledger base from
  `docs/provenance/REVIEW-BASE.dcf` and the last commit touching the runtime.
  `SOURCE-MANIFEST.csv` binds the working files, including tools and the
  historical ledger. Regenerate it after accepting any changes.
- `INVENTORY.csv` contains extracted lines, expression hashes and Git traces.
  The generator and validator examine committed definitions in chronological
  topological order. Added keys use the first appearance since the pinned
  ledger revision. Retained keys use the first occurrence through that revision.
  `KEY-LINEAGE.csv` preserves prior commits and evidence when a trace changes.
  The original pinned ledger can still be checked in its historical form.
  A revised ledger must identify the first occurrence of every key.
- `EXPECTED-KEYS.csv` and `PROVENANCE.csv` are proposals. Changed definitions
  lose the prior reviewer and date. Their earlier credit remains subject to
  confirmation. Unknown origins and incomplete terms block validation.
- `FILE-CHANGES.csv` compares raw runtime file hashes against the Git tree
  at the review base. `OUTSIDE-SYMBOLS.csv` lists changed lines outside
  indexed definitions with their prior or current coordinates. The generator
  requests a zero-context Myers text diff with the indent heuristic and no
  inter-hunk context. It rejects binary inputs and missing or inconsistent
  hunks for changed nonempty files. Check the full diff even when the symbol
  queue is empty.
- `TRANSITION.csv` includes removed keys and metadata-only revisions.
  `HISTORY-APPEND.csv` is a pending worksheet in the history schema.
  `LOCATIONS.csv` maps unchanged entries to current lines.
  `CITATIONS.csv` covers the role evidence in the attribution record.

Inspect the full file diffs alongside the symbol changes. Confirm new origins,
role evidence, terms, expression changes and removals. After review, append
the accepted transition to the inventory history and reconcile the independent
keys, ledger and both checksums in the attribution record. Keep the original
records in history. Generate a fresh source manifest from the reviewed inputs.
The proposal command never writes approvals or replaces canonical files.

The history checker reads the prior ledger and exact history bytes at the
pinned Git revision. Preserve those bytes. Append one accepted row per key
in the final transition. Match each active row to the final attribution,
hashes, source lines, status, reviewer and date. Use `metadata-changed` even
when only generator evidence or a classification changes. A removal keeps
the old evidence and hash, uses `retired` status, leaves the current lines
and accepted hash empty and requires a separate reviewer and date. Keep the
base fixed throughout review. Advance it only after the accepted ledger and
history have been committed and the next review starts.

Each new history row carries two SHA-256 digests in its evidence field.
They cover all named ledger fields, including notes, origins and language.
The missing side of an addition or retirement is marked `-`. The encoding
uses the prefix `GEModelR-provenance-record-v1` and each field name and
value in schema order, each prefixed by its decimal UTF-8 byte length and
a colon. The checker uses openssl or digest. Earlier history stays byte exact.

Regenerate the pending rows whenever the proposed ledger changes. For
example, run the following in the development root with the approved ledger
still at the pinned base. Use a private copy of the proposed ledger with
the review fields completed for each active entry.

```r
source("tools/provenance_inventory.R")
prior = provenance_read_csv("docs/provenance/PROVENANCE.csv", provenance_columns)
candidate = provenance_read_csv("/tmp/GEModelR-reviewed.csv", provenance_columns)
inventory = provenance_collect_sources(".", include_git = TRUE)
provenance_validate_inventory(candidate, inventory[c("path", "symbol")], inventory)
rows = provenance_history_rows(prior, candidate, inventory)
write.csv(rows, "/tmp/GEModelR-pending-history.csv", row.names = FALSE)
```

Review the regenerated rows before assigning dispositions. Supply a reviewer
and date for each retirement. Required fields reject placeholders including
`NA`, `<NA>` and `N/A` regardless of case or surrounding whitespace. This
also applies to reviewers for source and serialization approvals.

The addition recommendations are private, scoped to a key, introduction
commit and expression hash. Unmatched additions remain unclassified.
See the [source review notes](../../docs/provenance/RECONCILIATION.md).

## Review changed source privately

Use a clean development checkout with full history. The tests replay the
native, ledger, serializer and migration claims on the specific commits
listed in `tests/testthat/helper-baseline-artifacts.R`. Missing development
history prevents that replay. The original fingerprints, fixture checks
and approval of the original serializer remain specific to those bytes.

```sh
rtk Rscript --vanilla tools/source_review.R --propose /tmp/private-review/SOURCE-MANIFEST.csv
rtk Rscript --vanilla tools/provenance_inventory.R --check
rtk Rscript --vanilla tools/source_review.R --verify
rtk Rscript --vanilla tools/check_release_gates.R --offline
```

Choose a new file in an existing private directory outside the checkout.
The proposal lists paths and SHA-256 hashes of the current code, native
sources, compatibility fixtures, selected checks and provenance records.
It leaves the historical normalization and hashes intact. Recreate it after
any change to those inputs, including a reviewed ledger update. The standalone
inventory check requires a matching `docs/release/SOURCE-MANIFEST.csv` after
the symbol and review-field checks pass. It reports byte comparison and
history separately and requires both independent review records below.
The source verifier additionally runs the identity and serializer checks.

The tracked-source identity check compares against the historical occurrence
inventory plus `docs/release/IDENTITY-CHANGES.csv`. The comparison covers
line moves, README link edits, a removed temporary-file prefix in the
serializer and the replacement of two inherited parser helpers by one
scanner. The ledger retains their common upstream origin. The identity
check pins both input digests. It rejects new
keys, category changes, increases in occurrence counts and edits to immutable
evidence. When the private source manifest is tracked, the current check also
requires exactly one reference to the predecessor fixture. Its CSV row must
match the reviewed schema, filename and SHA-256 digest. The original migration
check continues to use its original inventory.

To inspect future drift, run `tools/seal_phase03_identity.R --propose-exact-rows`
with `--output` pointing to a new private CSV outside the checkout. Compare each
row to the original inventory and inspect the corresponding source lines.
Keep the historical records intact. Recheck both digests and regenerate the
source manifest after a technical comparison changes. This check grants no
source, serialization or release approval.

Review the provenance keys and expressions, identity occurrences, serializer
delta and predecessor behavior before recording a decision. The verifier
expects the reviewed CSV under `docs/release/` and two independent single-row
DCF records in that directory. Use the fields `Schema`, `SHA256`, `Reviewer`,
`Date` (YYYY-MM-DD) and `State` (pending or approved) in that order.

| Private record | Schema | SHA-256 of |
| --- | --- | --- |
| SOURCE-REVIEW.dcf | gemodelr-source-review-v2 | SOURCE-MANIFEST.csv |
| SERIALIZATION-REVIEW.dcf | gemodelr-serialization-review-v2 | R/modelSerialization.R |

Keep review evidence private. Classify these files as excluded in the
public-source policy before recording a final manifest. The verifier
checks the records and runs identity, serializer and original-artifact
checks. A reviewer must independently attest to the decision. Missing
records leave verification pending. The offline gate checks provenance,
rights and name evidence first, so an earlier failure can mask pending
source review. Publication always requires separate authorization.
