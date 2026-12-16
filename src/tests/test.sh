#!/bin/bash

# Generate all Rust code that Ebi can generate.
# Needs to be re-run on every change in command structure.

# Fail on first error
set -e

# Clear generated Rust code files
> src/tests/cli_tests_autogen.rs
> src/tests/command_tests_autogen.rs
> src/tests/io_tests_autogen.rs
> src/surfaces/javascript/javascript_autogen.rs
> src/surfaces/python/python_module_autogen.rs
> src/surfaces/java/java_autogen.rs

cargo fmt
cargo clippy -- --A warnings
cargo doc --no-deps

# Generate Rust code files
cargo run --features test_generation itself tests cli -o src/tests/cli_tests_autogen.rs
cargo run --features test_generation itself tests commands -o src/tests/command_tests_autogen.rs
cargo run --features test_generation itself tests io -o src/tests/io_tests_autogen.rs
cargo run --features surface_generation -- itself surface javascript -o src/surfaces/javascript/javascript_autogen.rs
cargo run --features surface_generation -- itself surface python -o src/surfaces/python/python_module_autogen.rs
cargo run --features surface_generation -- itself surface java rust -o src/surfaces/java/java_autogen.rs

# Check compilation
cargo check --features javascript
cargo check --features python
cargo check --features java

# Check default completely
cargo test --verbose

# Check commands with compile features
cargo test --features exactarithmetic --package ebi --lib -- tests::tests_autogen::tests --nocapture
cargo test --features approximatearithmetic --package ebi --lib -- tests::tests_autogen::tests --nocapture
cargo test --features javascript --package ebi --lib -- tests::tests_autogen::tests --nocapture

# Clear generated Rust code files
> src/tests/cli_tests_autogen.rs
> src/tests/command_tests_autogen.rs
> src/tests/io_tests_autogen.rs
> src/surfaces/javascript/javascript_autogen.rs
> src/surfaces/python/python_module_autogen.rs
> src/surfaces/java/java_autogen.rs

cargo fmt

echo "Ebi passed the tests."