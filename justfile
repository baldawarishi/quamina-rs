# quamina-rs task runner
# Run `just` to see all available recipes.

# Default: list recipes
default:
    @just --list

# Run fast tests (skips slow suites like citylots)
[group('dev')]
test *args:
    cargo test {{args}}

# Run the full test suite including ignored/slow tests
[group('dev')]
test-all:
    cargo test -- --include-ignored

# Run a single test by name with output
[group('dev')]
test-one name:
    cargo test {{name}} -- --nocapture

# Format code
[group('dev')]
fmt:
    cargo fmt

# Run cargo check + clippy + fmt check
[group('dev')]
check:
    cargo check
    cargo clippy --all-targets --all-features -- -D warnings
    cargo fmt -- --check

# Run matching benchmarks (optional filter)
[group('bench')]
bench *filter:
    cargo bench {{filter}}

# Compare against a saved baseline
[group('bench')]
bench-compare name:
    cargo bench -- --baseline {{name}}

# Run dhat heap profiling benchmark
[group('bench')]
bench-memory:
    cargo bench --features dhat-heap memory

# Build WASM and start the playground dev server
[group('playground')]
playground: playground-build
    cd playground && python3 serve.py

# Build WASM module only
[group('playground')]
playground-build:
    cd playground && bash build.sh

# Run full validation: miri + fuzz + kani
[group('validate')]
validate duration="600":
    #!/usr/bin/env bash
    set -euo pipefail
    echo "=== MIRI ==="
    cargo +nightly miri test -- --test-threads=1
    echo "=== FUZZ ==="
    for target in fuzz_add_pattern fuzz_match_event fuzz_flatten_json fuzz_lifecycle; do
      echo "--- $target ({{duration}}s) ---"
      cargo +nightly fuzz run "$target" -- -max_total_time={{duration}} -timeout=10
    done
    echo "=== KANI ==="
    cargo kani --output-format terse
    echo "=== DONE ==="

# Run Miri tests only
[group('validate')]
miri:
    cargo +nightly miri test -- --test-threads=1

# Run fuzz targets (configurable duration in seconds)
[group('validate')]
fuzz duration="600":
    #!/usr/bin/env bash
    set -euo pipefail
    for target in fuzz_add_pattern fuzz_match_event fuzz_flatten_json fuzz_lifecycle; do
      echo "--- $target ({{duration}}s) ---"
      cargo +nightly fuzz run "$target" -- -max_total_time={{duration}} -timeout=10
    done

# Run Kani proofs only
[group('validate')]
kani:
    cargo kani --output-format terse

# Package and build the crate the way the release workflow publishes it
[group('release')]
publish-check:
    cargo publish --dry-run --locked

# Tag origin/main with the crate version and push it; GitHub publishes after approval
[group('release')]
publish: publish-check
    #!/usr/bin/env bash
    set -euo pipefail
    git fetch origin main
    if [ "$(git rev-parse HEAD)" != "$(git rev-parse origin/main)" ]; then
      echo "HEAD is not origin/main; check out the merged release commit first." >&2
      exit 1
    fi
    tag="v$(sed -n 's/^version = "\(.*\)"/\1/p' Cargo.toml | head -n1)"
    echo "About to push tag $tag, which publishes quamina $tag to crates.io once approved."
    echo "Press Enter to continue or Ctrl-C to abort..."
    read -r _
    git tag "$tag"
    git push origin "$tag"
    echo "Approve the publish: https://github.com/baldawarishi/quamina-rs/actions/workflows/release.yml"

# Run the smoke example
[group('release')]
smoke:
    cargo run --example smoke

# Check upstream sync (fails if behind)
[group('dev')]
[no-exit-message]
upstream:
    ./scripts/check-upstream.sh

# Update .go-upstream-sync after porting
[group('dev')]
upstream-sync sha:
    echo "{{sha}}" > .go-upstream-sync
    ./scripts/check-upstream.sh

# Run mutation testing on the full codebase
[group('validate')]
mutants *args:
    cargo mutants -vV --in-place {{args}}

# Run mutation testing only on code changed vs main
[group('validate')]
mutants-diff *args:
    #!/usr/bin/env bash
    set -euo pipefail
    git diff origin/main.. > /tmp/quamina-mutants.diff
    cargo mutants -vV --in-diff /tmp/quamina-mutants.diff --in-place {{args}}

# Mutation gate for one file (or `regex` for part of it): 0 missed, 0 timeout
[group('validate')]
mutants-verify file regex='':
    ./scripts/mutants-verify.sh {{file}} {{regex}}

# caffeinate keeps the laptop awake; the watchdog kills cargo-mutants before the
# OS reboots, and a pressure kill reports INCOMPLETE, never a pass. nextest +
# lib-only come from .cargo/mutants.toml; scope with args like `--file src/...`.
# Full-tree local mutation sweep with the macOS memory-pressure watchdog
[group('validate')]
mutants-local *args:
    #!/usr/bin/env bash
    set -euo pipefail
    cd "{{justfile_directory()}}"
    OOM_FLAG="$(pwd)/target/mutants-local.oom"
    export OOM_FLAG
    rm -f "$OOM_FLAG"
    source scripts/mutants-watchdog.sh
    caffeinate=()
    command -v caffeinate >/dev/null 2>&1 && caffeinate=(caffeinate -i)
    start_watchdog
    trap stop_watchdog EXIT
    rc=0
    "${caffeinate[@]}" cargo mutants -vV --iterate --baseline skip \
        -j 4 --timeout 10 {{args}} || rc=$?
    stop_watchdog
    trap - EXIT
    if [[ -f "$OOM_FLAG" ]]; then
        echo "INCOMPLETE: run killed under memory pressure — result is NOT trustworthy" >&2
        exit 1
    fi
    exit "$rc"

# Start LLM Agent in this repo (currently claude-code with dangerously-skip-permissions)
[group('agent')]
ai:
    cd {{justfile_directory()}} && claude --dangerously-skip-permissions

# Regenerate the XSD regex catalog the regexp tests check against, from the
# latest upstream; review new or changed cases before committing the result
[group('data')]
regexp-catalog:
    curl -sfL https://raw.githubusercontent.com/qt4cg/xslt40-test/master/tests/misc/regex-syntax/_regex-syntax-test-set.xml \
        | cargo run --example gen_regexp_catalog -- testdata/regexp-catalog.txt.gz

# Regenerate RE2's exhaustive whole-string results from the local Go install
[group('data')]
re2-fullmatch:
    bzcat "$(go env GOROOT)/src/regexp/testdata/re2-exhaustive.txt.bz2" \
        | cargo run --release --example gen_re2_fullmatch -- testdata/re2-exhaustive-fullmatch.txt.gz

# Regenerate the Unicode general category tables for a Unicode version, e.g. 17.0.0
[group('data')]
unicode-tables version:
    curl -sfL https://www.unicode.org/Public/{{version}}/ucd/UnicodeData.txt \
        | cargo run --example gen_unicode_categories -- {{version}} src/unicode_category_tables.rs
