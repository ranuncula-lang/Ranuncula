#!/bin/sh
# 標準の拡張 (正規表現) の wasm のモジュール stdext/regex.wasm を作り直す。
# Rust と wasm32-unknown-unknown のターゲットが必要:
#   rustup target add wasm32-unknown-unknown
set -e
cd "$(dirname "$0")"
cargo build --release --target wasm32-unknown-unknown --manifest-path regex/Cargo.toml --target-dir ../_cargo
cp ../_cargo/wasm32-unknown-unknown/release/ranuncula_regex.wasm regex.wasm
