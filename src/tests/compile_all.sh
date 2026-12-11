#!/bin/bash

# Check compilation of all features

# Fail on first error
set -e

# Check compilation
cargo check --features javascript
cargo check --features python
cargo check --features java
cargo check --features test_generation
cargo check --features surface_generation
cargo check --features surface_generation
cargo check --features exactarithmetic
cargo check --features approximatearithmetic

echo "Ebi compiled with all features."