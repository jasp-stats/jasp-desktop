# MTW import notes — the classic Minitab reader (`.mtw`/`.mpj`/`.mtp`)

JASP reads classic Minitab worksheets through the **mtw-ffi** library: a
clean-room Rust reader with a plain C ABI, vendored as the git submodule
[`Libraries/MTW-FFI`](Libraries/MTW-FFI) (upstream:
`https://github.com/jasp-stats/MTW-FFI`). The consumer side is
`MinitabOldImporter` (`Desktop/data/importers/minitaboldimporter.*`); the build
wiring is `Tools/CMake/MtwFFI.cmake`.

## How the library gets into the build

The crate is **built from the submodule checkout with cargo** as part of the
JASP build — a Rust toolchain (rustup, stable) must be on the `PATH` of every
JASP build host, or configure fails with a message pointing here. There are no
prebuilt artifacts to fetch: bumping the submodule commit is all it takes to
adopt a new library version.

- Artifact: `Libraries/MTW-FFI/target/release/{libmtw_ffi.a,mtw_ffi.lib}`
  (Windows links the CRT statically via the submodule's `.cargo/config.toml`).
- The C header is the submodule's `crates/mtw-ffi/mtw.h` (cbindgen-generated,
  committed, drift-guarded by `cargo test -p mtw-ffi --test header_sync`).
- `Tools/CMake/MtwFFI.cmake` re-runs cargo when the crate sources change and
  probes the ABI at configure time: a tiny program is compiled **and run**
  against the built library, and `mtw_abi_version()` must match
  `MTW_FFI_ABI_EXPECTED`. Adding FFI symbols is additive and keeps the ABI at
  1; changing/removing them must bump the version (here and in JASP).

## What the format gives us (and what it does not)

Reverse-engineered from sample files; the per-column metadata that survived
into the FFI surface:

- `mtw_column_kind` — storage kind: 0 = empty, 1 = numeric, 2 = text.
- `mtw_column_data_type` — the file's *declared* data type (modern-era files
  only): 0 = empty/placeholder, 1 = numeric, **2 = date**, 3 = text; -1 when
  the grammar has no such field (legacy-era MTB12/13, MTP). A date column
  stores f64 day serials on the Excel-compatible epoch (serial 1 =
  1900-01-01, so serial 25569 = 1970-01-01); datetimes carry the time as the
  fractional day part. `MinitabOldImportColumn` rewrites serials to JASP's
  canonical days-since-1970 / seconds-since-1970-UTC at import.
- `mtw_column_decimals`, `mtw_column_extrema`, `mtw_column_text_width` —
  display-format crumbs; exact semantics of some fields are not pinned.

**Currency is *not* exposed as a typed fact.** The numeric format record
carries a display-format family (a u32 triple in the record's "rest"); one
real-world sample (the Sales column of `Weekly Sales.mtw`, family `(0, 4, 2)`)
is *plausibly* a currency format, but a single sample cannot pin the family
code table, and the record carries no currency code/symbol that could be
mapped to an ISO code. Guessing would mistype columns, so JASP keeps such
columns scale. The raw record rides `mtw_metadata_json` (`rest_hex`) — with a
second known-currency sample the family code can be pinned and surfaced then.
Text cells that *spell* an amount (`"$1,234.56"`) are a different matter:
those go through the shared content detection like every other importer.

## Reproducing the submodule bump flow

```sh
git submodule update --init Libraries/MTW-FFI
cd Libraries/MTW-FFI
cargo build --release -p mtw-ffi     # what the JASP build runs
cargo test  --workspace              # fixtures-based unit tests + header sync
MTW_WRITE_HEADER=1 cargo test -p mtw-ffi --test header_sync   # after an API change
```

Then commit the submodule and bump the pin in jasp-desktop
(`git add Libraries/MTW-FFI`).
