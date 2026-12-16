# `openapi-interfaces`: Automatically generate `GET`, `POST`, `PUT` and JSON Merge Patch schemas for OpenAPI

**EXPERIMENTAL.** Details subject to change.

This tool extends [OpenAPI 3.1.0](https://github.com/OAI/OpenAPI-Specification/blob/main/versions/3.1.0.md) with the ability to generate related schemas automatically. Specifically, you can define a single interface type `Widget`, and automatically generate:

- `Widget` (for `GET` requests)
- `WidgetPost`
- `WidgetPut`
- `WidgetMergePatch` (for `PATCH` requests using [JSON Merge Patch](https://datatracker.ietf.org/doc/html/rfc7396) format, which is basically a nicely formalized "partial `PUT`")

## Installation

To install the latest version, first make sure you have a Rust toolchain. You
can [install one using these instructions](https://rustup.rs/). Then run:

```sh
cargo install -f openapi-interfaces
```

We will provide binaries at some point.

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

You can mark parts of a spec and compile the same source into several specs, for example a public spec and an internal one. You choose the marker keys. They must start with `x-`.

```yaml
paths:
  /members:
    get:
      x-internal: true # This operation is not in the public spec.
      # ...
components:
  interfaces:
    Account:
      members:
        name:
          required: true
          schema:
            type: string
        plan:
          x-internal: true # Not in Account, AccountPost, AccountPut or AccountMergePatch.
          required: true
          schema:
            type: string
```

```sh
# Public: remove everything marked `x-internal: true`.
openapi-interfaces api.interfaces.yml --exclude x-internal -o api.yml
# Internal: keep everything, and remove only the marker.
openapi-interfaces api.interfaces.yml --strip x-internal -o api.internal.yml
# Two markers at once. `--exclude KEY=VALUE` matches that value.
openapi-interfaces api.interfaces.yml --exclude x-audience=staff --exclude x-stage=beta -o partner.yml
```

- `--exclude KEY[=VALUE]` removes every part that has `KEY: VALUE`. `VALUE` defaults to `true` and is read as YAML, so `beta` is a string and `2` is a number.
- `--exclude KEY` accepts only the YAML booleans `true` and `false` as the value of `KEY`. `true` removes the part and `false` keeps it. Any other value, such as `"true"`, `yes`, `1` or `null`, is an error, so a mistyped value cannot publish a private part. `--exclude KEY=true` works the same way.
- `--exclude KEY=VALUE` with any other `VALUE` does not check values. `--exclude x-audience=staff` keeps a part that has `x-audience: customer`. If you use `--exclude KEY` and `--exclude KEY=VALUE` with the same key, `KEY` can be `true`, `false` or a `VALUE` that you name.
- `--strip KEY` keeps every part and removes only `KEY`. It accepts any value. Only a run with `--exclude KEY` finds a bad value, so always compile the public spec too when you check a source.
- Both flags can be repeated, and they can name the same key: `--exclude x-stage=beta --strip x-stage` removes beta parts and the `x-stage` key from the rest.

Filtering happens after `$includeFiles` is resolved, so markers in included files work the same way, and before interfaces are expanded, so an excluded member is absent from every variant.

A marker works on an operation, a component of any kind, an interface, an interface member, a schema property, a `oneOf`, `allOf` or `anyOf` item, a parameter, a response and a header, including beside `$ref` or `$interface`. Excluding a property also removes it from its schema's `required`, `dependentRequired` and `dependentSchemas`. Excluding every operation on a path removes the path. Excluding a member in an interface that uses `$includes` removes it from that interface only.

Both flags look for markers in every part of the spec, but never in data. Text inside `example`, `examples`, `default`, `enum` and `const`, inside the `parameters` and `requestBody` of a link, and inside the value of any `x-` key, is data and is never changed. A property, member or schema whose name is a marker key is not a marker. A marker on something that cannot be removed on its own, such as the `schema` of a member or the `items` of an array, is an error that says where to put it instead. A marker on a part that `--exclude` can never remove, such as a tag, a server, a callback or a link, is also an error. `--strip` removes its key from those parts too.

Filtering fails, listing every problem at once, when a marker has a bad value, or when a kept part refers to an excluded part through `$ref`, `$interface`, `$includes`, a discriminator `mapping`, `discriminatorMemberName` or a `security` requirement. When a kept component was used before filtering and only excluded parts used it, you get a warning that names it. Pass `--fail-on-unused` to make that an error.

### `x-` keys on interfaces and members

Interfaces and members are not part of the output, so an `x-` key on one has nowhere to go. A key that `--exclude` or `--strip` names is a marker and never appears in the output, even when its value does not exclude the part. Any other `x-` key on an interface or member is an error, so a misspelled marker such as `x-interal` is caught instead of being ignored. Other unknown keys are errors, as before. `$ref` and `$interface` allow no `x-` keys beside them, so a key that either flag names is always removed there. Elsewhere in the spec, `x-` keys are passed through to the output as usual unless `--strip` names them.

With neither `--exclude` nor `--strip`, the output is the same as before these flags existed.
