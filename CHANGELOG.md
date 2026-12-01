# Changelog

## Unreleased

### Enhancements

- Properly document the three comparison types in the crate documentation.

### Fixes

- Fix overflows in relative comparisons.
  - **Note**: This changes the behavior slightly. Numbers that previously (incorrectly) compared
    equal now no longer do. This only impacts *relative comparisons* with *large values* close to
    the limit of the underlying number type.

## v1.0.1

### Fixes

- Fix comparison between slices and containers of different lengths.

## v1.0.0

### Breaking Changes

- Prevent `Assertion` objects from being assigned to `let` bindings without obstacles.
  - Only one `Assertion` is meant to exist at a time in any given scope.

### Improvements

- `ApproxEq` is now implemented for `LinkedList`.
- Documentation has been improved a bit.

## v0.1.1

### Improvements

- Specify `rust-version` in `Cargo.toml`, and run CI against that version.
- Improve docs a bit, and shorten the readme to better surface information.

## v0.1.0

Initial release.
