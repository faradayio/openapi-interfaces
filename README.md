# `openapi-interfaces`: Automatically generate `GET`, `POST`, `PUT` and JSON Merge Patch schemas for OpenAPI

**EXPERIMENTAL.** Details subject to change.

This tool extends [OpenAPI 3.1.0](https://github.com/OAI/OpenAPI-Specification/blob/main/versions/3.1.0.md) with the ability to generate related schemas automatically. Specifically, you can define a single interface type `Widget`, and automatically generate:

- `Widget` (for `GET` requests)
- `WidgetPost`
- `WidgetPut`
- `WidgetMergePatch` (for `PATCH` requests using [JSON Merge Patch](https://datatracker.ietf.org/doc/html/rfc7396) format, which is basically a nicely formalized "partial `PUT`")

## Installation

We no longer publish this tool to crates.io. The version there, 0.4.0, is out of date.

Download a binary for Linux or macOS from the [releases page](https://github.com/faradayio/openapi-interfaces/releases).

Or build a release from source. First make sure you have a Rust toolchain. You can [install one using these instructions](https://rustup.rs/). Then run this, with the version you want as the tag:

```sh
cargo install -f --locked --git https://github.com/faradayio/openapi-interfaces --tag v0.5.0 openapi-interfaces
```

## Usage

```sh
openapi-interfaces --help
openapi-interfaces api_with_interfaces.yml -o api.yml
```

## OpenAPI extensions

This tool defines a new `components.interfaces` section, which allows specifying "interface" types. For example:

```yaml
components:
  # You can declare schemas normally if you wish.
  schemas: {}

  # But we also support interface definitions.
  interfaces:
    Resource:
      emit: false # Do not include this in generated output.
      members:
        id:
          required: true
          schema:
            # Normal OpenAPI / JSON Schema definitions.
            type: string
            format: uuid
    Widget:
      # Include all fields from `Resource`.
      $includes: "Resource"
      members:
        # We can override properties from `Resource` using JSON
        # Merge Patch syntax.
        id:
          schema:
            example: e35a3c8d-5486-49ec-9b23-6747afc19570
        name:
          required: true
          mutable: true
          schema:
            type: string
        comment:
          mutable: true
          schema:
            type: string
        readonly:
          required: true
          # This can't be updated once the object is created.
          mutable: false
          # But we do allow this to be set at creation time.
          # If omitted, `initializable` defaults to the value
          # of the `mutable` option.
          initializable: true
          schema:
            type: string
```

This will automatically generate four `Widget` types:

```yaml
components:
  schemas:
    Widget: ...
    WidgetPost: ...
    WidgetPut: ...
    WidgetMergePatch: ...
```

For the complete definitions, see [`example_output.yml`](./examples/example_output.yml).

### Referring to interfaces

We can then refer to interfaces using the new `$interface` key, with an appropriate variant:

```yaml
paths:
  /widgets:
    post:
      requestBody:
        required: true
        content:
          application/json:
              schema:
                # This becomes `$ref: "#/components/schemas/WidgetPost`.
                $interface: "Widget#Post"
      responses:
        201:
          content:
            application/json:
              schema:
                # This becomes `$ref: "#/components/schemas/Widget`.
                $interface: "Widget"
```

Possible options are:

- `Widget`: The type returned by `GET` and other methods that provide a complete resource from the server.
- `Widget#Post`: The type passed to a `POST` request.
- `Widget#Put`: The type passed to a `PUT` request. May also be used as the base type for applying `#MergePatch` values.
- `Widget#MergePatch`: A [JSON Merge Patch](https://datatracker.ietf.org/doc/html/rfc7396) schema that can be passed to `PATCH`.
- `Widget#SameAsInterface`: **May only be used inside `components.interfaces`.** This is a shortcut value that says "When generating a `#Get` interface, include `$ref: "components.schemas.Widget`. When generating a `#Post` interface, include `$ref: "components.schemas.WidgetPost`." In other words, use the same variant selector as the containing interface. Useful for when compound types are sent over the wire.

## Compiling one source into several specs

You can compile one source into a public spec and an internal spec. Add a [specification extension](https://spec.openapis.org/oas/v3.1.0#specification-extensions) to each endpoint. An extension is a key that starts with `x-`. You choose its name.

```yaml
paths:
  /widgets:
    get:
      x-published: true # In the public spec.
      # ...
  /staff:
    get:
      x-published: false # Only in the internal spec.
      # ...
```

```sh
# Public: only the endpoints that have `x-published: true`, and what they use.
openapi-interfaces api.interfaces.yml --filter-by-extension x-published -o api.yml
# Internal: every endpoint, without the extension.
openapi-interfaces api.interfaces.yml --remove-extension x-published -o api.internal.yml
```

`--filter-by-extension KEY` keeps an endpoint only if it has `KEY: true`, so a new endpoint is not public by accident:

| Endpoint | Result |
|---|---|
| `KEY: true` | In the output. |
| `KEY: false` | Not in the output. |
| No `KEY` | Error. The error names each endpoint with no `KEY`, so every endpoint says whether it is published. |

Do not add `KEY` to components and tags. `--filter-by-extension` keeps a component if an endpoint in the output uses it, directly or through another component. It keeps a tag if an endpoint in the output has it, and keeps the parents of that tag. This includes the schemas that come from interfaces: if no endpoint in the output uses `WidgetPut`, `WidgetPut` is not in the output.

`--remove-extension KEY` keeps every endpoint and every component, and removes only `KEY`. You can repeat it. You can also use both flags, for example `--filter-by-extension x-partner --remove-extension x-published`. With neither flag, `KEY` stays in the output.

These are errors, for the `KEY` of both flags:

- `KEY` with a value that is not `true` or `false`, such as `"true"`, `yes` or `1`.
- `KEY` in a place that is not an endpoint. **`KEY` cannot hide a field.** Every field of a schema that a public endpoint uses is public.
- `KEY` on no endpoint, which is usually a spelling error. For `--filter-by-extension`, at least one endpoint must have `KEY: true`.

It is also an error if an endpoint in the output has a link to an endpoint that is not in the output.

More details:

- A webhook follows the same rules as an endpoint in `paths`. Each operation in the `additionalOperations` of a webhook is an endpoint, and needs its own `KEY`. A `$ref` in a webhook cannot have `KEY`, so `--filter-by-extension` removes it with a warning.
- `--filter-by-extension` does not change the other top-level parts of the spec, such as `info` and `servers`. It also does not change other `x-` keys, or look for references inside them.
- `--filter-by-extension` follows references such as `#/components/schemas/Widget`. A reference to an anchor, such as `#widget`, is an error. If a reference starts with a file name or a URL, `--filter-by-extension` ignores it, even if it names the same file.
- If a schema has a `discriminator`, list its subtypes in `oneOf` or `mapping`. `--filter-by-extension` does not find a subtype that only refers to its parent with `allOf`.
