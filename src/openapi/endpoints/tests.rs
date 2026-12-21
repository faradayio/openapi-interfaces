//! Tests for `--filter-by-extension` and `--remove-extension`.

use std::path::Path;

use anyhow::Result;
use pretty_assertions::assert_eq;

use super::{Compiled, ExtensionFlags};
use crate::openapi::{
    included_files::resolve_included_files, OpenApi, Scope, Transpile,
};

const SOURCE: &str = "examples/endpoint_extensions/source.yml";

/// The flag `--filter-by-extension key`.
fn filter_by_extension(key: &str) -> ExtensionFlags {
    ExtensionFlags {
        filter_by_extension: Some(key.parse().unwrap()),
        ..ExtensionFlags::default()
    }
}

/// The flags `--remove-extension key`, for each key.
fn remove_extensions(keys: &[&str]) -> ExtensionFlags {
    ExtensionFlags {
        remove_extensions: keys.iter().map(|key| key.parse().unwrap()).collect(),
        ..ExtensionFlags::default()
    }
}

/// Compile the file at `path`.
fn compile_file(path: &str, flags: &ExtensionFlags) -> Result<Compiled> {
    let path = Path::new(path);
    let mut api = OpenApi::from_path(path)?;
    resolve_included_files(&mut api, path)?;
    api.transpile_endpoints(flags, &Scope::default())
}

/// Compile the spec in `yaml`, which omits the `openapi` version.
fn compile(yaml: &str, flags: &ExtensionFlags) -> Result<Compiled> {
    let yaml = format!("openapi: \"3.1.0\"\n{}", yaml);
    serde_yaml::from_str::<OpenApi>(&yaml)?
        .transpile_endpoints(flags, &Scope::default())
}

/// The text of the output, and the warnings, of `yaml`.
fn output_and_warnings(yaml: &str, flags: &ExtensionFlags) -> (String, Vec<String>) {
    let Compiled { api, warnings } = compile(yaml, flags).unwrap();
    (serde_yaml::to_string(&api).unwrap(), warnings)
}

/// The error from compiling `yaml`, which must fail.
fn error(yaml: &str, flags: &ExtensionFlags) -> String {
    match compile(yaml, flags) {
        Ok(Compiled { api, .. }) => panic!(
            "should not compile:\n{}",
            serde_yaml::to_string(&api).unwrap()
        ),
        Err(err) => format!("{:#}", err),
    }
}

/// An endpoint that is published, for tests that need one to compile.
const PUBLISHED: &str = "
paths:
  /published:
    get:
      x-published: true
      responses: {}
";

#[test]
fn filter_by_extension_keeps_published_endpoints_and_what_they_use() {
    let Compiled { api, warnings } =
        compile_file(SOURCE, &filter_by_extension("x-published")).unwrap();
    let expected =
        OpenApi::from_path(Path::new("examples/endpoint_extensions/published.yml"))
            .unwrap();
    assert_eq!(api, expected);
    assert_eq!(warnings, Vec::<String>::new());
}

#[test]
fn remove_extension_keeps_every_endpoint_and_changes_nothing_else() {
    let Compiled { api, warnings } =
        compile_file(SOURCE, &remove_extensions(&["x-published"])).unwrap();
    let source = std::fs::read_to_string(SOURCE).unwrap();
    let without_extensions = source
        .lines()
        .filter(|line| !line.trim_start().starts_with("x-published:"))
        .map(|line| format!("{}\n", line))
        .collect::<String>();
    let expected = serde_yaml::from_str::<OpenApi>(&without_extensions)
        .unwrap()
        .transpile(&Scope::default())
        .unwrap();
    assert_eq!(api, expected);
    assert_eq!(warnings, Vec::<String>::new());
}

#[test]
fn with_no_flags_extensions_and_unused_components_stay_in_the_output() {
    let Compiled { api, warnings } =
        compile_file(SOURCE, &ExtensionFlags::default()).unwrap();
    let expected = OpenApi::from_path(Path::new(SOURCE))
        .unwrap()
        .transpile(&Scope::default())
        .unwrap();
    assert_eq!(api, expected);
    assert!(serde_yaml::to_string(&api)
        .unwrap()
        .contains("x-published: true"));
    assert_eq!(warnings, Vec::<String>::new());
}

#[test]
fn extensions_in_included_files_work_the_same_way() {
    let Compiled { api, .. } = compile_file(
        "examples/endpoint_extensions/include_files/base.yml",
        &filter_by_extension("x-published"),
    )
    .unwrap();
    assert_eq!(api.paths.keys().collect::<Vec<_>>(), ["/open"]);
    assert_eq!(api.components.schemas.keys().collect::<Vec<_>>(), ["Open"]);
}

#[test]
fn filter_by_extension_fails_on_every_endpoint_with_no_extension() {
    let yaml = "
paths:
  /shown:
    get: { x-published: true, responses: {} }
  /hidden:
    get: { x-published: false, responses: {} }
  /forgotten:
    get: { responses: {} }
    post: { responses: {} }
webhooks:
  lost: { post: {} }
";
    assert_eq!(
        error(yaml, &filter_by_extension("x-published")),
        "found 3 problem(s) with extensions:
  - `paths[\"/forgotten\"].get` has no `x-published`. Add `x-published: true` to publish it, or `x-published: false` to keep it private.
  - `paths[\"/forgotten\"].post` has no `x-published`. Add `x-published: true` to publish it, or `x-published: false` to keep it private.
  - `webhooks.lost.post` has no `x-published`. Add `x-published: true` to publish it, or `x-published: false` to keep it private."
    );
}

#[test]
fn an_endpoint_with_no_extension_is_fine_without_filter_by_extension() {
    let yaml = "
paths:
  /shown:
    get: { x-published: true, responses: {} }
  /forgotten:
    get: { responses: {} }
";
    for flags in [
        ExtensionFlags::default(),
        remove_extensions(&["x-published"]),
    ] {
        let (output, warnings) = output_and_warnings(yaml, &flags);
        assert!(output.contains("/forgotten"), "{}", output);
        assert_eq!(warnings, Vec::<String>::new());
    }
}

#[test]
fn an_extension_value_that_is_not_a_boolean_is_an_error_for_both_flags() {
    for value in [
        "\"true\"", "yes", "1", "null", "~", "\"\"", "[true]", "{a: 1}",
    ] {
        let yaml = format!(
            "{}  /bad:\n    get:\n      x-published: {}\n      responses: {{}}\n",
            PUBLISHED, value
        );
        for flags in [
            filter_by_extension("x-published"),
            remove_extensions(&["x-published"]),
        ] {
            let error = error(&yaml, &flags);
            assert!(
                error.contains("`paths[\"/bad\"].get` sets `x-published` to")
                    && error.contains("It must be `true` or `false`"),
                "{}: {}",
                value,
                error
            );
        }
    }
}

#[test]
fn an_extension_that_is_not_on_an_endpoint_is_an_error_for_both_flags() {
    let cases = [
        ("the document", "x-published: true\n", "The top level of the spec"),
        (
            "a tag",
            "tags: [{ name: a, x-published: true }]\n",
            "`tags[0]`",
        ),
        (
            "a webhook, above its methods",
            "webhooks: { made: { x-published: true, post: { x-published: true } } }\n",
            "`webhooks.made`",
        ),
        (
            "a schema",
            "components: { schemas: { A: { type: string, x-published: true } } }\n",
            "`components.schemas.A`",
        ),
        (
            "a property",
            "components: { schemas: { A: { type: object, properties: { b: { type: string, x-published: false } } } } }\n",
            "`components.schemas.A.properties.b`",
        ),
        (
            "the schema of a member",
            "components: { interfaces: { A: { members: { b: { schema: { type: string, x-published: true } } } } } }\n",
            "`components.interfaces.A.members.b.schema`",
        ),
        (
            "a parameter",
            "components: { parameters: { A: { name: a, x-published: true } } }\n",
            "`components.parameters.A`",
        ),
        (
            "a response",
            "components: { responses: { A: { content: {}, x-published: true } } }\n",
            "`components.responses.A`",
        ),
        (
            "the responses of a webhook",
            "webhooks: { made: { post: { x-published: true, responses: { x-published: true } } } }\n",
            "`webhooks.made.post.responses`",
        ),
        (
            "an example",
            "components: { parameters: { A: { name: a, examples: { b: { x-published: true } } } } }\n",
            "`components.parameters.A.examples.b`",
        ),
        (
            "the webhooks",
            "webhooks: { x-published: true, made: { post: { x-published: true } } }\n",
            "`webhooks`",
        ),
        (
            "the callbacks of a webhook",
            "webhooks: { made: { post: { x-published: true, callbacks: { x-published: yes } } } }\n",
            "`webhooks.made.post.callbacks`",
        ),
        (
            "the parameters",
            "components: { parameters: { x-published: true } }\n",
            "`components.parameters`",
        ),
        (
            "the additional operations of a webhook",
            "webhooks: { made: { additionalOperations: { x-published: true, LINK: { x-published: true } } } }\n",
            "`webhooks.made.additionalOperations`",
        ),
        (
            "an operation that is not an endpoint",
            "components: { pathItems: { A: { get: { x-published: true } } } }\n",
            "`components.pathItems.A.get`",
        ),
    ];
    for (name, part, location) in cases {
        let yaml = format!("{}{}", PUBLISHED, part);
        for flags in [
            filter_by_extension("x-published"),
            remove_extensions(&["x-published"]),
        ] {
            let error = error(&yaml, &flags);
            assert!(
                error.contains(&format!("{} has `x-published`", location))
                    && error.contains("works only on an endpoint"),
                "{}: {}",
                name,
                error
            );
        }
    }
}

#[test]
fn an_extension_on_an_interface_or_a_member_is_an_error() {
    for interface in [
        "{ x-published: true, members: {} }",
        "{ members: { a: { x-published: true, schema: { type: string } } } }",
    ] {
        let yaml = format!(
            "{}components: {{ interfaces: {{ A: {} }} }}\n",
            PUBLISHED, interface
        );
        let error = error(&yaml, &filter_by_extension("x-published"));
        assert!(error.contains("unknown field `x-published`"), "{}", error);
    }
}

#[test]
fn every_problem_is_reported_at_once() {
    let yaml = "
tags: [{ name: a, x-published: true }]
paths:
  /a:
    get: { x-published: 1, responses: {} }
    post: { x-published: yes, responses: {} }
    put: { responses: {} }
";
    let error = error(yaml, &filter_by_extension("x-published"));
    for problem in [
        "`paths[\"/a\"].get` sets",
        "`paths[\"/a\"].post` sets",
        "`paths[\"/a\"].put` has no `x-published`",
        "`tags[0]` has `x-published`",
    ] {
        assert!(error.contains(problem), "{}", error);
    }
}

#[test]
fn extension_text_in_data_and_names_is_not_an_extension() {
    let yaml = "
paths:
  /a:
    get:
      x-published: true
      responses:
        200:
          content:
            application/json:
              schema:
                type: object
                properties:
                  x-published: { type: boolean }
                example: { x-published: not an extension }
                default: { x-published: not an extension }
              examples:
                one: { value: { x-published: not an extension } }
      x-other: { x-published: not an extension }
";
    for flags in [
        filter_by_extension("x-published"),
        remove_extensions(&["x-published"]),
    ] {
        let (output, _) = output_and_warnings(yaml, &flags);
        assert_eq!(output.matches("x-published: not an extension").count(), 4);
        assert_eq!(output.matches("x-published:").count(), 5, "{}", output);
    }
}

#[test]
fn filter_by_extension_fails_when_it_would_keep_no_endpoint() {
    for yaml in [
        "paths: {}\n",
        "paths: { /a: { get: { responses: {} } } }\n",
        "paths: { /a: { get: { x-published: false, responses: {} } } }\n",
    ] {
        let error = error(yaml, &filter_by_extension("x-published"));
        assert!(
            error.contains("no endpoint has `x-published: true`"),
            "{}",
            error
        );
    }
}

#[test]
fn filter_by_extension_names_endpoints_without_the_extension_even_if_none_is_published(
) {
    let yaml = "
paths:
  /a: { get: { responses: {} } }
  /b: { get: { x-published: false, responses: {} } }
";
    let error = error(yaml, &filter_by_extension("x-published"));
    assert!(error.contains("no endpoint has `x-published: true`"));
    assert!(error.contains("`paths[\"/a\"].get` has no `x-published`"));
    assert!(!error.contains("/b"), "{}", error);
}

#[test]
fn filter_by_extension_fails_on_webhooks_that_it_cannot_read() {
    for (webhooks, location) in [
        ("[1]", "`webhooks`"),
        ("{ made: [1] }", "`webhooks.made`"),
        (
            "{ made: { additionalOperations: [1] } }",
            "`webhooks.made.additionalOperations`",
        ),
    ] {
        let yaml = format!("{}webhooks: {}\n", PUBLISHED, webhooks);
        let error = error(&yaml, &filter_by_extension("x-published"));
        assert!(
            error.contains(&format!("{} must be a mapping", location)),
            "{}",
            error
        );
    }
    // An empty key has no endpoints.
    let yaml = format!("{}webhooks:\n", PUBLISHED);
    compile(&yaml, &filter_by_extension("x-published")).unwrap();
}

#[test]
fn each_additional_operation_of_a_webhook_is_an_endpoint() {
    let yaml = "
webhooks:
  made:
    additionalOperations:
      LINK: { x-published: true, operationId: link }
      PURGE: { x-published: false, operationId: purge }
  hidden:
    additionalOperations:
      LINK: { x-published: false, operationId: hidden }
  empty:
    additionalOperations:
";
    let (output, _) = output_and_warnings(yaml, &filter_by_extension("x-published"));
    let output = serde_yaml::from_str::<serde_json::Value>(&output).unwrap();
    assert_eq!(
        output["webhooks"],
        serde_json::json!({
            "made": { "additionalOperations": { "LINK": { "operationId": "link" } } }
        })
    );

    let (output, _) = output_and_warnings(yaml, &remove_extensions(&["x-published"]));
    assert!(output.contains("purge") && output.contains("hidden"));
    assert!(!output.contains("x-published"), "{}", output);

    let misplaced =
        "webhooks: { made: { additionalOperations: { x-published: true } } }";
    let misplaced = error(misplaced, &filter_by_extension("x-published"));
    assert!(misplaced.contains("found 1 problem(s)"), "{}", misplaced);

    let without = "webhooks: { made: { additionalOperations: { LINK: {} } } }";
    assert!(error(without, &filter_by_extension("x-published"))
        .contains("`webhooks.made.additionalOperations.LINK` has no `x-published`"));
}

#[test]
fn a_boolean_schema_with_the_name_of_an_extension_is_not_an_extension() {
    let yaml = format!(
        "{}components: {{ parameters: {{ A: {{ schema: {{ properties: {{ x-published: true }} }} }} }} }}\n",
        PUBLISHED
    );
    let (output, _) = output_and_warnings(&yaml, &remove_extensions(&["x-published"]));
    assert!(output.contains("x-published: true"), "{}", output);
}

#[test]
fn the_parents_of_a_used_tag_are_kept() {
    let yaml = "
tags:
- { name: top }
- { name: middle, parent: top }
- { name: used, parent: middle }
- { name: unused, parent: top }
paths:
  /a:
    get: { x-published: true, tags: [used], responses: {} }
";
    let (output, _) = output_and_warnings(yaml, &filter_by_extension("x-published"));
    let output = serde_yaml::from_str::<serde_json::Value>(&output).unwrap();
    let tags = output["tags"].as_array().unwrap();
    let names = tags.iter().map(|tag| &tag["name"]).collect::<Vec<_>>();
    assert_eq!(names, ["top", "middle", "used"]);
}

#[test]
fn names_in_older_schema_keywords_are_not_keywords() {
    let yaml = "
webhooks:
  made:
    post:
      x-published: true
      requestBody:
        content:
          a/b:
            schema:
              definitions: { value: { $ref: '#/components/schemas/Cat' } }
              dependencies: { default: { $ref: '#/components/schemas/Dog' } }
              $dynamicRef: '#/components/schemas/Fox'
components:
  schemas:
    Cat: { type: string }
    Dog: { type: string }
    Fox: { type: string }
    Owl: { type: string }
";
    let Compiled { api, .. } =
        compile(yaml, &filter_by_extension("x-published")).unwrap();
    let names = api.components.schemas.keys().collect::<Vec<_>>();
    assert_eq!(names, ["Cat", "Dog", "Fox"]);
}

#[test]
fn remove_extension_fails_when_there_is_no_extension_to_remove() {
    let error = error(
        PUBLISHED,
        &remove_extensions(&["x-published", "x-publishd"]),
    );
    assert!(error.contains("no endpoint has `x-publishd`"), "{}", error);
    assert!(!error.contains("`x-published`"), "{}", error);
}

#[test]
fn one_run_can_keep_by_one_extension_and_remove_others() {
    let yaml = "
paths:
  /both:
    get: { x-partner: true, x-published: true, responses: {} }
  /partner:
    get: { x-partner: true, x-published: false, responses: {} }
  /published:
    get: { x-partner: false, x-published: true, x-beta: true, responses: {} }
";
    let flags = ExtensionFlags {
        filter_by_extension: Some("x-partner".parse().unwrap()),
        // `x-beta` is only on an endpoint that is left out, which is fine.
        remove_extensions: vec![
            "x-published".parse().unwrap(),
            "x-beta".parse().unwrap(),
        ],
    };
    let (output, warnings) = output_and_warnings(yaml, &flags);
    assert!(output.contains("/both"));
    assert!(output.contains("/partner"));
    assert!(!output.contains("/published"));
    assert!(!output.contains("x-"), "{}", output);
    assert_eq!(warnings, Vec::<String>::new());
}

#[test]
fn naming_an_extension_twice_is_the_same_as_naming_it_once() {
    let flags = ExtensionFlags {
        filter_by_extension: Some("x-published".parse().unwrap()),
        remove_extensions: vec!["x-published".parse().unwrap(); 2],
    };
    compile(PUBLISHED, &flags).unwrap();
    let yaml = format!("{}tags: [{{ x-published: true }}]\n", PUBLISHED);
    let error = error(&yaml, &flags);
    assert_eq!(error.matches("tags[0]").count(), 1, "{}", error);
}

#[test]
fn an_extension_that_no_flag_names_stays_in_the_output() {
    let yaml =
        "paths: { /a: { get: { x-published: true, x-beta: yes, responses: {} } } }";
    let (output, _) = output_and_warnings(yaml, &filter_by_extension("x-published"));
    assert!(output.contains("x-beta: yes"), "{}", output);
}

#[test]
fn webhooks_follow_the_same_rule_as_endpoints() {
    let yaml = "
webhooks:
  made:
    summary: Kept.
    post:
      x-published: true
      requestBody: { content: { a/b: { schema: { $ref: '#/components/schemas/Made' } } } }
    put: { x-published: false }
  hidden:
    post: { x-published: false }
  elsewhere:
    $ref: '#/components/pathItems/Elsewhere'
components:
  pathItems: { Elsewhere: { post: {} } }
  schemas: { Made: { type: string }, Other: { type: string } }
";
    let (output, warnings) =
        output_and_warnings(yaml, &filter_by_extension("x-published"));
    let output = serde_yaml::from_str::<serde_json::Value>(&output).unwrap();
    let webhooks = output["webhooks"].as_object().unwrap();
    assert_eq!(webhooks.keys().collect::<Vec<_>>(), ["made"]);
    let made = webhooks["made"].as_object().unwrap();
    assert_eq!(made.keys().collect::<Vec<_>>(), ["post", "summary"]);
    assert_eq!(made["post"].get("x-published"), None);
    assert_eq!(
        output["components"],
        serde_json::json!({ "schemas": { "Made": { "type": "string" } } })
    );
    assert_eq!(warnings.len(), 1, "{:?}", warnings);
    assert!(warnings[0].contains("`webhooks.elsewhere` has a `$ref`"));
}

#[test]
fn remove_extension_also_works_on_webhooks() {
    let yaml = "
webhooks:
  made:
    parameters: []
    post: { x-published: true }
    put: { x-published: false }
";
    let (output, _) = output_and_warnings(yaml, &remove_extensions(&["x-published"]));
    assert!(output.contains("post:") && output.contains("put:"));
    assert!(!output.contains("x-published"), "{}", output);
}

/// The names of the components that are left when the one published endpoint is
/// `operation`.
fn components_used_by(operation: &str, components: &str) -> Vec<String> {
    let yaml = format!(
        "paths: {{ /a: {{ get: {{ x-published: true, responses: {{}}, {} }} }} }}\ncomponents:\n{}",
        operation, components
    );
    let Compiled { api, .. } =
        compile(&yaml, &filter_by_extension("x-published")).unwrap();
    let output = serde_json::to_value(&api).unwrap();
    output["components"]
        .as_object()
        .unwrap()
        .iter()
        .flat_map(|(section, components)| {
            components
                .as_object()
                .unwrap()
                .keys()
                .map(move |name| format!("{}.{}", section, name))
        })
        .collect()
}

#[test]
fn every_kind_of_reference_keeps_what_it_refers_to() {
    let components = "
  schemas:
    'With space': { type: string }
    Dog.v1: { type: string }
    Cat: { type: string }
    Nested: { type: object, properties: { a: { type: string } } }
    Extra: { type: string }
  parameters: { P: { name: p, schema: { $ref: '#/components/schemas/Cat' } }, Extra: {} }
  headers: { H: {}, Extra: {} }
  examples: { E: { value: 1 }, Extra: {} }
  links: { L: {}, Extra: {} }
  callbacks: { C: { '{$url}': { post: { security: [{ S: [] }] } } }, Extra: {} }
  securitySchemes: { S: {}, Extra: {} }
";
    let schema = |schema: &str| {
        format!("parameters: [{{ name: a, in: query, schema: {} }}]", schema)
    };
    let cases: Vec<(String, &[&str])> = vec![
        (
            schema("{ $ref: '#/components/schemas/With%20space' }"),
            &["schemas.With space"],
        ),
        (
            schema("{ oneOf: [], discriminator: { propertyName: k, mapping: { d: Dog.v1, c: '#/components/schemas/Cat' } } }"),
            &["schemas.Cat", "schemas.Dog.v1"],
        ),
        (
            schema("{ $ref: '#/components/schemas/Nested/properties/a' }"),
            &["schemas.Nested"],
        ),
        (
            "parameters: [{ $ref: '#/components/parameters/P' }]".to_owned(),
            &["parameters.P", "schemas.Cat"],
        ),
        (
            "parameters: [{ name: a, examples: { one: { $ref: '#/components/examples/E' } } }]".to_owned(),
            &["examples.E"],
        ),
        (
            "callbacks: { c: { $ref: '#/components/callbacks/C' } }".to_owned(),
            &["callbacks.C", "securitySchemes.S"],
        ),
        ("security: [{ S: [] }]".to_owned(), &["securitySchemes.S"]),
        (
            "x-other: { $ref: '#/components/schemas/Cat' }".to_owned(),
            &[],
        ),
    ];
    for (operation, expected) in cases {
        assert_eq!(
            components_used_by(&operation, components),
            expected,
            "{}",
            operation
        );
    }

    let response = "
paths:
  /a:
    get:
      x-published: true
      responses:
        200:
          content: {}
          headers: { X-A: { $ref: '#/components/headers/H' } }
          links: { next: { $ref: '#/components/links/L' } }
components:
  headers: { H: {}, Extra: {} }
  links: { L: {}, Extra: {} }
";
    let (output, _) =
        output_and_warnings(response, &filter_by_extension("x-published"));
    assert!(output.contains("H: {}") && output.contains("L: {}"));
    assert!(!output.contains("Extra"), "{}", output);
}

#[test]
fn only_the_interface_variants_that_an_endpoint_uses_are_kept() {
    let yaml = "
paths:
  /a:
    patch:
      x-published: true
      requestBody: { content: { a/b: { schema: { $interface: 'Child#MergePatch' } } } }
      responses: {}
components:
  interfaces:
    Base: { members: { a: { mutable: true, schema: { type: string } } } }
    Child: { $includes: Base, members: { b: { mutable: true, schema: { type: string } } } }
";
    let Compiled { api, .. } =
        compile(yaml, &filter_by_extension("x-published")).unwrap();
    let schemas = api.components.schemas.keys().collect::<Vec<_>>();
    assert_eq!(schemas, ["ChildMergePatch"]);
}

#[test]
fn a_handwritten_schema_that_only_a_generated_schema_uses_is_kept() {
    // `Parent#Post` becomes `ParentPost`, which refers to `ChildPost`. Nothing in
    // the source refers to `ChildPost` by name.
    let yaml = "
paths:
  /a:
    post:
      x-published: true
      requestBody: { content: { a/b: { schema: { $interface: 'Parent#Post' } } } }
      responses: {}
components:
  interfaces:
    Child: { emit: false, members: { a: { schema: { type: string } } } }
    Parent:
      members:
        child: { initializable: true, schema: { $interface: 'Child#SameAsInterface' } }
  schemas:
    ChildPost: { type: string }
    ChildPut: { type: string }
";
    let Compiled { api, .. } =
        compile(yaml, &filter_by_extension("x-published")).unwrap();
    let schemas = api.components.schemas.keys().collect::<Vec<_>>();
    assert_eq!(schemas, ["ChildPost", "ParentPost"]);
}

#[test]
fn a_published_link_to_an_unpublished_endpoint_is_an_error() {
    for link in [
        "{ operationId: hidden }",
        "{ operationRef: '#/paths/~1hidden/get' }",
    ] {
        let yaml = format!(
            "
paths:
  /a:
    get:
      x-published: true
      responses: {{ 200: {{ content: {{}}, links: {{ next: {} }} }} }}
  /hidden:
    get: {{ x-published: false, operationId: hidden, responses: {{}} }}
",
            link
        );
        let error = error(&yaml, &filter_by_extension("x-published"));
        assert!(
            error.contains("`paths[\"/a\"].get.responses.200.links.next` refers to")
                && error.contains("which is not in the output"),
            "{}",
            error
        );
        let published = yaml.replace("x-published: false", "x-published: true");
        compile(&published, &filter_by_extension("x-published")).unwrap();
        compile(&yaml, &remove_extensions(&["x-published"])).unwrap();
    }
}

#[test]
fn a_webhook_named_links_is_not_a_link() {
    let yaml = "webhooks: { links: { post: { x-published: true, operationId: a } } }";
    let (output, _) = output_and_warnings(yaml, &filter_by_extension("x-published"));
    assert!(output.contains("operationId: a"), "{}", output);
}

#[test]
fn a_webhook_with_a_ref_keeps_only_its_own_published_methods() {
    let yaml = "
webhooks:
  made:
    $ref: '#/components/pathItems/P'
    post: { x-published: true }
components: { pathItems: { P: { put: {} } } }
";
    let (output, warnings) =
        output_and_warnings(yaml, &filter_by_extension("x-published"));
    assert!(output.contains("post: {}"), "{}", output);
    assert!(!output.contains("$ref") && !output.contains("pathItems"));
    assert_eq!(warnings.len(), 1);
    assert!(warnings[0].contains("`webhooks.made` has a `$ref`"));
}

#[test]
fn filter_by_extension_fails_on_a_reference_that_it_cannot_follow() {
    for (schema, problem) in [
        ("{ $ref: '#gizmo' }", "refers to `#gizmo`"),
        ("{ $dynamicRef: '#node' }", "refers to `#node`"),
        ("{ $interface: Widget }", "has `$interface`"),
        (
            "{ $ref: '#/components/schemas' }",
            "refers to `#/components/schemas`",
        ),
    ] {
        let yaml = format!(
            "webhooks: {{ made: {{ post: {{ x-published: true, requestBody: {{ content: {{ a/b: {{ schema: {} }} }} }} }} }} }}",
            schema
        );
        let error = error(&yaml, &filter_by_extension("x-published"));
        assert!(
            error.contains(&format!(
                "`webhooks.made.post.requestBody.content[\"a/b\"].schema` {}",
                problem
            )),
            "{}",
            error
        );
        // Nothing is dropped, so there is nothing to follow.
        compile(&yaml, &remove_extensions(&["x-published"])).unwrap();
        // It does not matter in a component that is dropped.
        let unused = format!(
            "{}components: {{ headers: {{ A: {{ schema: {} }} }} }}\n",
            PUBLISHED, schema
        );
        compile(&unused, &filter_by_extension("x-published")).unwrap();
    }
}

#[test]
fn filter_by_extension_fails_on_an_anchor_in_a_mapping_or_a_link() {
    for (content, location) in [
        (
            "{ a/b: { schema: { discriminator: { propertyName: a, mapping: { d: '#dog' } } } } }",
            "schema.discriminator.mapping.d` refers to `#dog`",
        ),
        (
            "{ a/b: { encoding: { a: { headers: { b: { links: { n: { operationRef: '#dog' } } } } } } } }",
            "links.n` refers to `#dog`",
        ),
    ] {
        let yaml = format!(
            "webhooks: {{ made: {{ post: {{ x-published: true, requestBody: {{ content: {} }} }} }} }}",
            content
        );
        let error = error(&yaml, &filter_by_extension("x-published"));
        assert!(error.contains(location), "{}", error);
    }
}

#[test]
fn the_warning_for_a_webhook_with_a_ref_names_the_extension() {
    let yaml = "
webhooks:
  made:
    $ref: '#/components/pathItems/P'
    post: { x-published: true }
components: { pathItems: { P: { put: {} } } }
";
    let (_, warnings) = output_and_warnings(yaml, &filter_by_extension("x-published"));
    assert_eq!(
        warnings,
        ["`webhooks.made` has a `$ref`, which cannot have `x-published`, so `--filter-by-extension` removes the `$ref`. To keep the methods that it refers to, write them in `webhooks.made`."]
    );
}

#[test]
fn a_method_that_we_do_not_know_is_an_endpoint() {
    let yaml = "
webhooks:
  made:
    query: { x-published: true }
    search: { x-published: false }
";
    let (output, _) = output_and_warnings(yaml, &filter_by_extension("x-published"));
    assert!(output.contains("query") && !output.contains("search"));

    let without = "webhooks: { made: { query: {} } }";
    assert!(error(without, &filter_by_extension("x-published"))
        .contains("`webhooks.made.query` has no `x-published`"));
}

#[test]
fn a_security_requirement_can_name_a_scheme_by_its_path() {
    let yaml = "
webhooks:
  made:
    post:
      x-published: true
      security: [{ '#/components/securitySchemes/Used': [], named: [] }]
components:
  securitySchemes: { Used: { type: http }, named: { type: http }, Unused: { type: http } }
";
    let (output, _) = output_and_warnings(yaml, &filter_by_extension("x-published"));
    let output = serde_yaml::from_str::<serde_json::Value>(&output).unwrap();
    let schemes = output["components"]["securitySchemes"].as_object().unwrap();
    assert_eq!(schemes.keys().collect::<Vec<_>>(), ["Used", "named"]);

    let anchor = yaml.replace("#/components/securitySchemes/Used", "#used");
    assert!(error(&anchor, &filter_by_extension("x-published"))
        .contains("`webhooks.made.post.security[0]` refers to `#used`"));
}

#[test]
fn the_default_mapping_of_a_discriminator_is_a_reference() {
    for target in ["Other", "'#/components/schemas/Other'"] {
        let schema = format!(
            "{{ discriminator: {{ propertyName: a, defaultMapping: {} }} }}",
            target
        );
        let yaml = format!(
            "webhooks: {{ made: {{ post: {{ x-published: true, requestBody: {{ content: {{ a/b: {{ schema: {} }} }} }} }} }} }}
components: {{ schemas: {{ Other: {{ type: string }}, Unused: {{ type: string }} }} }}",
            schema
        );
        let Compiled { api, .. } =
            compile(&yaml, &filter_by_extension("x-published")).unwrap();
        let names = api.components.schemas.keys().collect::<Vec<_>>();
        assert_eq!(names, ["Other"], "{}", target);
    }
}

#[test]
fn the_data_value_of_an_example_is_data() {
    let yaml = "
tags: [{ name: hidden }]
webhooks:
  made:
    post:
      x-published: true
      requestBody:
        content:
          a/b:
            examples:
              one:
                dataValue: { x-published: true, $ref: '#widget', tags: [hidden] }
";
    for flags in [
        filter_by_extension("x-published"),
        remove_extensions(&["x-published"]),
    ] {
        let (output, _) = output_and_warnings(yaml, &flags);
        assert_eq!(output.matches("x-published: true").count(), 1);
    }
    let (output, _) = output_and_warnings(yaml, &filter_by_extension("x-published"));
    assert!(!output.contains("name: hidden"), "{}", output);
}

#[test]
fn extension_keys_must_start_with_x() {
    for key in ["published", "", "x-", "X-published", "x-published=true"] {
        assert!(key.parse::<super::ExtensionKey>().is_err(), "{:?}", key);
    }
}
