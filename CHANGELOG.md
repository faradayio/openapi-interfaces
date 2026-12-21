# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/), and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## 0.5.0 - 2026-12-21

### Added

- Stable release. It adds `--filter-by-extension` and `--remove-extension`, which compile one source into several specs. See [`CHANGELOG.md`](https://github.com/faradayio/openapi-interfaces/blob/main/CHANGELOG.md) for all changes since 0.4.0.

### Changed

- See the "Changed" section in 0.5.0-rc.1. The text of the output looks different, and a command-line usage error now exits with 2 instead of 1.

### Fixed

- `--filter-by-extension` keeps a security scheme that a `security` requirement names by its path, such as `#/components/securitySchemes/Key`.
- `--filter-by-extension` keeps a schema that only a `defaultMapping` uses.
- Both flags treat the `dataValue` of an example as data.
- The warning for a webhook with a `$ref` names the extension, and says what the flag removes.

## 0.5.0-rc.1 - 2026-12-18

### Added

- `--filter-by-extension KEY` keeps only the endpoints that have `KEY: true`, and the components and tags that they use. `KEY` is a specification extension that you choose, such as `x-published`. An endpoint without `KEY` is an error. See "Compiling one source into several specs" in the README.
- `--remove-extension KEY` keeps every endpoint and removes only `KEY`.

### Changed

- Output is written with `serde_yaml` 0.9 instead of 0.8. YAML 1.2 parsers read the same data, but the text looks different. It has single quotes instead of double quotes, and block scalars for multi-line strings. List items are indented to their key. Strings such as `yes`, `no`, `12:30` and `2021-10-05T14:48:00.000Z` are no longer quoted, so YAML 1.1 parsers such as PyYAML read them as other types.
- A command-line usage error, such as an unknown flag, now exits with 2 instead of 1. An error in the input file still exits with 1. The text of `--help` and of usage errors is also different. The command line now uses `clap` 4 instead of `structopt`.

### Fixed

- Strings that look like numbers with leading zeros, such as `"00001"`, are quoted in the output, so YAML 1.2 parsers read them as strings. This requires `serde_yaml` 0.9.25 or later.

## 0.4.0 - 2022-06-13

### Changed

- `--avoid-type-null` is now deprecated, and acts as an alias for `--use-nullable-for-merge-patch`. This flag now generates complete OpenAPI 3.0-compatible MergePatch types using a clever hack based on `nullable: true` and `oneOf:`. It also now sets the file version number to `openapi: 3.0.0` when used, because 3.1 does not support `nullable: true`.

## 0.3.0 - 2022-06-13

### Added

- Stable release. See [`CHANGELOG.md`](https://github.com/faradayio/openapi-interfaces/blob/main/CHANGELOG.md) for details of fixes and features since 0.2.1.

### Changed

- See the "Changed" section in v0.2.2-beta.4. This should only affect people using `discriminator` and `oneOf` interfaces.

## 0.3.0-rc.3 - 2022-06-10

### Fixed

- Include the discriminator in `Put` types, as originally planned (#31).

## 0.3.0-rc.2 - 2022-06-09

### Fixed

- Fix bug where we generated spurious `type: ~` entries for certain schema types using `oneOf` (#30).

## 0.3.0-rc.1 - 2022-06-08

### Added

- Binaries for Linux and Mac systems ([#27](https://github.com/faradayio/openapi-interfaces/issues/27)).
- Allow including definitions from external files using `$includeFiles` ([#24](https://github.com/faradayio/openapi-interfaces/issues/24)). See [`examples/include_files/`](https://github.com/faradayio/openapi-interfaces/tree/main/examples/include_files) for an example of how this works. Start from `base.yml`.

### Changed

- See the "Changed" section in v0.2.2-beta.4. This should only affect people using `discriminator` and `oneOf` interfaces.

### Fixed

- Improved error messages in many cases ([#28](https://github.com/faradayio/openapi-interfaces/issues/28)).

## 0.2.2-beta.5 - 2022-06-03

### Fixed

- Published release is made from the public `main` branch.

## 0.2.2-beta.4 - 2022-06-03 [YANKED]

### Fixed

- Copy the `description` of an interface to all the variants we generate ([#23](https://github.com/faradayio/openapi-interfaces/issues/23)). This will allow removing the `allOf` workaround that has been used with Readme.com.
- Emit `type: "object"` for interfaces using `oneOf` ([#13](https://github.com/faradayio/openapi-interfaces/issues/13)).

### Changed

- BREAKING: Completely overhaul how we handle `oneOf` interfaces and discriminators ([#18](https://github.com/faradayio/openapi-interfaces/issues/18)). This work is ongoing and not yet fully documented, but you can find a working example in [`examples/oneof_example.yml`](https://github.com/faradayio/openapi-interfaces/blob/main/examples/oneof_example.yml). This will require changing existing YAML files to use the new, TypeScript-like style. However, this feature is still **incomplete**. For ongoing discussion, see ([#26](https://github.com/faradayio/openapi-interfaces/issues/26)).

## 0.2.2-beta.3 - 2022-04-22

### Added

- Added support for `title` in interfaces.

### Fixed

- Pass through `description` in interfaces.
- Do not output `discriminator: null` if no discriminator is present.

### Fixed

- Pass through

## 0.2.2-beta.2 - 2022-04-16

### Added

- **Experimental:** Add `title` and `description` to the `oneOf` schemas introduced for `MergePatch` types. The goal here is to make auto-generated documentation prettier.

## 0.2.2-beta.1 - 2022-04-15

### Added

- **Experimental:** Add support for using `oneOf` in interfaces. See [`oneof_example.yml`](https://github.com/faradayio/openapi-interfaces/blob/main/examples/oneof_example.yml) and [`oneof_example_output.yml`](https://github.com/faradayio/openapi-interfaces/blob/main/examples/oneof_example_output.yml) for example input and output.

## 0.2.1 - 2022-04-12

### Added

- Allow a [`description` field](https://github.com/OAI/OpenAPI-Specification/blob/main/versions/3.1.0.md#fixed-fields-19) as an optional sibling to`$interface` and `$ref`. This will be included in the generated `$ref` field.

## 0.2.0 - 2021-10-02

### Added

- If `--avoid-type-null` is passed, generate `MergePatch` types that with the schema `type: object`. This allows basic compatibility with OpenAPI 3.0, but it skips all merge patch validation.
- When run on OpenAPI 3.0 files, act as if `--avoid-type-null` were set.

### Changed

- BREAKING: Don't generate schemas that would only match the empty object. For example, if an object has no mutable fields, don't generate the `MergePatch` or `Put` variants.

## 0.1.3 - 2021-10-02

More fixes for 0.1.1. It looks like we need more regression tests for the corner cases.

### Fixed

- Fixed bug introduced in 0.1.1 that broke `$ref` and `$interface` in `MergePatch` types.

## 0.1.2 - 2021-10-02

### Fixed

- Fixed bug introduced in 0.1.1 that prevented using `$ref` and `$interface` in with array schemas.
- Cleaned up some error messages.

## 0.1.1 - 2021-10-01

### Added

- Added support for `components.responses`.
- Slightly improved error messages for interfaces and schemas.

## 0.1.0 - 2021-09-23

### Added

- Initial implementation of interface generation.
