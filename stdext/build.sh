#!/bin/sh
# Rebuild the wasm module stdext/regex.wasm of the standard extension (regular expressions).
# Requires Rust and the wasm32-unknown-unknown target:
#   rustup target add wasm32-unknown-unknown
set -e
cd "$(dirname "$0")"
cargo build --release --target wasm32-unknown-unknown --manifest-path regex/Cargo.toml --target-dir ../_cargo
cp ../_cargo/wasm32-unknown-unknown/release/ranuncula_regex.wasm regex.wasm
