# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- Discover alignments for DirectlyFollowsGraph.
- The object `LogOfAlignments` is an aligned log with trace and event attributes. Such a log can be obtained using alignments, and it can be used to perform stochastic alignment-based discovery.

### Changed

- EbiInput now carries an EbiInputSource, which indicates where the input was derived from, such as the file name and the ImporterParameterValues.
- Importing has been revamped to allow importing objects by providing ImporterParameters. Importing methods are now consistently called `try_read`, `try_read_cli` and `try_read_default`.
- Policy from now on is that a technique should not require &mut if it is not expected to change its input(s). A consequence is that if there are multiple inputs, it is the responsibility of the caller to ensure they use the same ActivityKey (the Ebi command should thus do this). This removes the need for &mut, which allows the use of these techniques in Arc settings, and should be more efficient in chains of techniques.

## [0.3.42] - 2026-12-20

### Added

- Roots are now computed with the `Real` type alias from [ebi_arithmetic](https://crates.io/crates/ebi_arithmetic) (which wraps [hyperreal::Real](https://crates.io/crates/hyperreal)).
- A helper to validate (well, make a best guess) on whether an alignment belongs to a model. 
- Commands such as fitness and escaping-edges-precision now accept both alignments (which will be validated) or the model directly.

### Changed

- Jensen-Shannon conformance and its sampling variant now support exact arithmetic.
- Several techniques, when called from Rust, required `Box<dyn EbiTrait...>` as input. As this limits their applicability, where possible, these have been replaced with `&dyn EbiTrait...`. If you get an error, try to not `Box` the input, or call `.as_ref()` or `as_mut()`.
- The `math` module has been renamed `helpers`, and techniques that are not directly accessible as commands have been moved there.
- Technique modules have been renamed to match their location in the Ebi command tree. Furthermore, all technique traits are re-exported from the `techniques` module.
- A deprecation warning for Python functions has been added where these functions have changed.
- `HashMap`s have had their hasher replaced to `FnvDefaultHasher`, as Ebi does not need to be cryptographically secure.
- Alignments moved from blanket to macro-based implementations to support dedicated algorithms for certain structs (such as process trees). 

### Removed

- The `LogDiv`, `ContainsRoot` and `RootLogDiv` structs and their corresponding output machineries were removed.
- The traits `IterableLanguage` and `IterableStochasticLanguage` were removed as they would likely not see any use.