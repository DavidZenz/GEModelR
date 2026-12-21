# GEModel serialization contract

## Supported portable format

`model$saveState(file)` is the supported persistence entry point. It writes one
plain-list payload with `saveRDS(payload, file, version = 3L)`. The payload uses
schema identifier `gemodel-logical-state` and schema version 1 for whole-variable
closures. Active coordinate overrides use schema version 2, which adds a
`swaps` list with paired canonical `endo` and `exo` labels. Restoration rebuilds
the base closure, validates the pairs against the loaded sets and checks that
shocks still belong to exogenous coordinates. Earlier readers require a
checkpoint with no active swaps.

The saved shocks come from the next simulation's input, even if direct
`variableValues` assignment replaced a previous scenario. Multiple spellings
of one coordinate are summed before checking its closure role. The loader
checks each index against the reconstructed sets. Sparse exogenous variables
that were never shocked can retain their initial missing values after a solve.
Legacy models with an empty closure can still infer whole variables from shocks.

Both versions use these shared fields.

- `schema` and `schema_version`;
- `package_lineage`, containing exact package name, version, and source-lineage
  fingerprint scalars;
- `source`, containing the TABLO name, exact source bytes, source fingerprint,
  logical input data, and input-data fingerprint;
- `engine`, mutable `levels`, `closure`, and normalized `shocks`;
- accepted `solution`, public `data`, and `compact_output`;
- `memory_budget` and portable `diagnostics`.

Empty vectors and lists, singleton arrays, `NULL` list members, names,
dimensions, dimnames, missing values, and character encodings are retained by
the RDS transport and validated as part of the logical field structure.

`model$loadState(file)` reads artifacts from a trusted local boundary. It
rejects non-regular or empty files and checks the compressed input file-size
limit before RDS decoding. This pre-decode limit does not bound the in-memory
size of highly compressible RDS content: base R must expand the object before
package validation can inspect it. The decoded envelope is then checked for
exact schema, lineage, and field allowlists, primitive types, permitted attributes,
dimensions,
finiteness, element and byte limits, and both source fingerprints before an
isolated replacement model is constructed. Reconstruction uses the public
`loadTablo()` and `loadData()` workflow, then verifies closure and shock
identity, level names and dimensions, accepted solution size, and output
allowlists against that reconstructed model. An existing receiver is not
mutated unless every validation and reconstruction step completes.

Current files must carry the exact installed package name and version plus the
reviewed source-lineage fingerprint. GEModelR 0.4.0 reads schema 1 files
from 0.1.0, 0.1.1, 0.2.0 and 0.3.0 with that same fingerprint. It also reads
schema 2 files with coordinate swaps from 0.2.0 and 0.3.0. Restoring a checkpoint
preserves the engine, including legacy, for subsequent solves and estimates. When restoring legacy 0.1.0 files,
an extra update iterator is discarded only if the stored levels and accepted
data agree with the final member of its reconstructed domain. Saving again
writes the current GEModelR version.

The only predecessor package accepted is the exact
tagged predecessor package name, version, and fingerprint in
`migration/predecessor-fingerprints.dcf`, whose lineage must be reviewed and
whose reachability must be approved. Missing, untagged, malformed, stale, or
unallowlisted lineage is rejected before receiver mutation. An accepted
predecessor payload is normalized only in the isolated restore candidate;
subsequent `saveState()` output carries current package lineage and must be
written to a new trusted-local file during migration.

## Deliberately excluded runtime state

The supported payload never contains environments, functions, external
pointers, native factor handles, solver cache entries, compiler workspaces,
derived sparse indexes/specifications, or transient applied-shock and
post-simulation retry progress. Compiler functions and indexes are reconstructed
from the recorded source. Sparse/native cache and factor state start empty and
are rebuilt independently by later backend work; a Matrix solve does not create
a native cache entry.

The serialized source and loaded data are sufficient to rebuild the model; the
fingerprints detect identity mismatch or accidental artifact corruption. MD5 is
used only as deterministic local change detection, not as an authenticity or
security signature. Do not load payloads from untrusted parties: base R must
decode the RDS object before package-level allowlist validation can run.

The default maximum logical payload and compressed input file size is 256 MiB
and the default per-value element limit is 50 million. After decoding, the same
byte limit is enforced against both the reserialized logical payload and its R
object size. Maintainers may lower these limits with
`options(GEModelR.serialization.max_bytes = ...)` and
`options(GEModelR.serialization.max_elements = ...)` for constrained local
workflows.
The predecessor option keys are rejected at both `saveState()` and
`loadState()` before output or receiver mutation, with the exact replacement
key and `MIGRATION.md` in the error.

## Compatibility-only raw object persistence

`saveRDS(model)` followed by `readRDS()` remains same-version compatibility-only
best effort. Raw reference-object serialization captures implementation
environments and generated functions, can be much larger than logical state,
and is not a stable portable or cross-version contract. It must not be used to
deserialize arbitrary untrusted reference objects and does not redefine the
supported `gemodel-logical-state` schema.
`loadState()` does not accept a raw ReferenceClass RDS.
