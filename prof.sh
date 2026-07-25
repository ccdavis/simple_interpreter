#!/usr/bin/env bash
# Generate profile.svg, a flamegraph of the interpreter running tests/mandelbrot.p.
#
# Needs `perf` and the `flamegraph` cargo package (cargo install flamegraph).
#
# Two wrinkles this script works around:
#
#  * /usr/bin/perf is a dispatcher that looks for a build matching `uname -r`. Under WSL2
#    the running kernel is a Microsoft build with no matching linux-tools package, so the
#    dispatcher fails even though a perfectly usable perf binary is installed. We find one
#    under /usr/lib/linux-tools and use it directly.
#  * WSL2 exposes no hardware PMU, so the default cycles event yields zero samples. The
#    cpu-clock software event works everywhere and is fine for a wall-clock flamegraph.

set -euo pipefail

PROGRAM=${1:-./tests/mandelbrot.p}
OUTPUT=${OUTPUT:-profile.svg}
BINARY=./target/release/rust-interpreter-demo

# Locate a working perf: an inherited $PERF if it actually exists, else the version
# matching the running kernel, else the newest one installed. Note that a stale $PERF
# exported by a shell profile is common here, so it is validated rather than trusted.
if [[ -n "${PERF:-}" && ! -x "$PERF" ]]; then
    echo "Ignoring PERF=$PERF (not executable)" >&2
    PERF=""
fi
if [[ -z "${PERF:-}" ]]; then
    if [[ -x "/usr/lib/linux-tools/$(uname -r)/perf" ]]; then
        PERF="/usr/lib/linux-tools/$(uname -r)/perf"
    else
        PERF=$(ls -d /usr/lib/linux-tools/*/perf 2>/dev/null | sort -V | tail -1 || true)
    fi
fi
if [[ -z "${PERF:-}" || ! -x "$PERF" ]]; then
    echo "No usable perf binary found. Install linux-tools, or set PERF=/path/to/perf." >&2
    exit 1
fi

if [[ ! -x "$BINARY" ]]; then
    echo "Building release binary first..." >&2
    cargo build --release
fi

# This toolchain mangles symbols with the Rust v0 scheme, which this perf build does not
# understand -- without help the flamegraph is a wall of _RNvNt... names. binutils' c++filt
# does understand v0, so fold the stacks through it and strip the crate disambiguators.
# --post-process is exec'd directly rather than via a shell, so it needs to be a script.
DEMANGLE=$(mktemp)
trap 'rm -f "$DEMANGLE"' EXIT
if command -v c++filt > /dev/null 2>&1; then
    printf '#!/bin/sh\nc++filt | sed -E "s/\\[[0-9a-f]{16}\\]//g"\n' > "$DEMANGLE"
else
    echo "c++filt not found; symbols will stay mangled" >&2
    printf '#!/bin/sh\ncat\n' > "$DEMANGLE"
fi
chmod +x "$DEMANGLE"

echo "perf:    $PERF" >&2
echo "program: $PROGRAM" >&2
echo "output:  $OUTPUT" >&2

# Frame pointers are absent from release builds, so unwind with DWARF; that needs the
# debug info enabled by [profile.release] debug = true in Cargo.toml.
PERF="$PERF" flamegraph \
    --deterministic \
    --cmd "record -F 499 -e cpu-clock --call-graph dwarf,4096" \
    --post-process "$DEMANGLE" \
    --title "rust-interpreter-demo: $(basename "$PROGRAM")" \
    -o "$OUTPUT" \
    -- "$BINARY" "$PROGRAM" > /dev/null

echo "Wrote $OUTPUT" >&2
