//! Tests for marker-based filtering. Each example in `examples/filter/` says
//! which flags to compile it with and what to compare it to.

use std::{fs, path::Path};

use anyhow::Result;
use pretty_assertions::assert_eq;

use super::{Exclusion, Filter, MarkerKey};
use crate::openapi::{
    included_files::resolve_included_files, OpenApi, Scope, Transpile,
};

/// A filter with these `--exclude` flags.
fn excluding(markers: &[&str]) -> Filter {
    Filter {
        exclude: markers.iter().map(|m| m.parse().unwrap()).collect(),
        ..Filter::default()
    }
}

/// A filter with these `--strip` flags.
fn stripping(keys: &[&str]) -> Filter {
    Filter {
        strip: keys.iter().map(|k| k.parse().unwrap()).collect(),
        ..Filter::default()
    }
}

/// Parse `api`, which came from `path`, filter it and compile it. Returns the
/// output and the warnings.
fn compile_parsed(
    mut api: OpenApi,
    path: &Path,
    filter: &Filter,
) -> Result<(OpenApi, Vec<String>)> {
    resolve_included_files(&mut api, path)?;
    let warnings = api.apply_filter(filter)?;
    Ok((api.transpile(&Scope::default())?, warnings))
}

/// Compile the example at `path` with `filter`.
fn compile(path: &str, filter: &Filter) -> Result<(OpenApi, Vec<String>)> {
    let path = Path::new(path);
    compile_parsed(OpenApi::from_path(path)?, path, filter)
}

/// Compile the example at `path` after replacing `from` with `to` in its text.
fn compile_edited(
    path: &str,
    from: &str,
    to: &str,
    filter: &Filter,
) -> Result<(OpenApi, Vec<String>)> {
    let text = fs::read_to_string(path)?;
    assert!(text.contains(from), "{:?} is not in {}", from, path);
    let api = OpenApi::from_str_named(path.to_owned(), text.replace(from, to))?;
    compile_parsed(api, Path::new(path), filter)
}

/// Compile the example at `path` with no filter.
fn compile_unfiltered(path: &str) -> OpenApi {
    compile(path, &Filter::default()).unwrap().0
}

/// Compile `path` with `filter`, and check that it compiles to the same output
/// as `expected` with no filter, with no warnings.
fn assert_compiles_like(path: &str, filter: &Filter, expected: &str) {
    let (output, warnings) = compile(path, filter).unwrap();
    assert_eq!(output, compile_unfiltered(expected));
    assert_eq!(warnings, Vec::<String>::new());
}

/// The error message from `result`, which must have failed.
fn error_message(result: Result<(OpenApi, Vec<String>)>) -> String {
    format!("{:#}", result.expect_err("should not compile"))
}

/// The error message from compiling `path` with `filter`.
fn error_from(path: &str, filter: &Filter) -> String {
    error_message(compile(path, filter))
}

/// The YAML text of `api`.
fn yaml(api: &OpenApi) -> String {
    serde_yaml::to_string(api).unwrap()
}

#[test]
fn excluding_removes_operations_parameters_responses_and_components() {
    assert_compiles_like(
        "examples/filter/operations.yml",
        &excluding(&["x-internal"]),
        "examples/filter/operations_expected.yml",
    );
}

#[test]
fn excluding_every_operation_on_a_path_removes_the_path() {
    let (output, _) = compile(
        "examples/filter/operations.yml",
        &excluding(&["x-internal"]),
    )
    .unwrap();
    let paths = yaml(&output);
    assert!(paths.contains("/widgets:"));
    assert!(!paths.contains("/internal_only"));
}

#[test]
fn excluding_removes_interfaces_members_and_one_of_items() {
    assert_compiles_like(
        "examples/filter/interfaces.yml",
        &excluding(&["x-internal"]),
        "examples/filter/interfaces_expected.yml",
    );
}

#[test]
fn an_excluded_member_is_absent_from_the_get_post_put_and_merge_patch_variants() {
    let (output, _) = compile(
        "examples/filter/interfaces.yml",
        &excluding(&["x-internal"]),
    )
    .unwrap();
    let schemas = &output.components.schemas;
    for variant in ["Person", "PersonPost", "PersonPut", "PersonMergePatch"] {
        let schema = serde_yaml::to_string(&schemas[variant]).unwrap();
        assert!(
            schema.contains("name:"),
            "{} should have name:\n{}",
            variant,
            schema
        );
        for member in ["role:", "legacy_id:", "internal_id:"] {
            assert!(
                !schema.contains(member),
                "{} should not have {}\n{}",
                variant,
                member,
                schema
            );
        }
    }
    assert!(!schemas.contains_key("Staff"));
    assert!(!schemas.contains_key("Robot"));
}

#[test]
fn excluding_removes_schemas_properties_and_one_of_all_of_and_any_of_items() {
    assert_compiles_like(
        "examples/filter/schemas.yml",
        &excluding(&["x-internal"]),
        "examples/filter/schemas_expected.yml",
    );
}

#[test]
fn marker_text_inside_data_and_names_that_look_like_markers_are_left_alone() {
    let unfiltered = compile_unfiltered("examples/filter/data.yml");
    for filter in [excluding(&["x-internal"]), stripping(&["x-internal"])] {
        let (output, warnings) = compile("examples/filter/data.yml", &filter).unwrap();
        assert_eq!(output, unfiltered);
        assert_eq!(warnings, Vec::<String>::new());
    }
}

#[test]
fn stripping_keeps_every_part_and_removes_only_the_marker() {
    assert_compiles_like(
        "examples/filter/strip.yml",
        &stripping(&["x-internal"]),
        "examples/filter/strip_expected.yml",
    );
}

#[test]
fn two_markers_work_in_one_run() {
    assert_compiles_like(
        "examples/filter/two_markers.yml",
        &excluding(&["x-audience=staff", "x-stage=beta"]),
        "examples/filter/two_markers_expected.yml",
    );
}

#[test]
fn markers_in_included_files_work_the_same_way() {
    assert_compiles_like(
        "examples/filter/include_files/base.yml",
        &excluding(&["x-internal"]),
        "examples/filter/include_files_expected.yml",
    );
}

#[test]
fn kept_parts_that_refer_to_excluded_parts_fail_with_every_problem_at_once() {
    let error =
        error_from("examples/filter/dangling.yml", &excluding(&["x-internal"]));
    let expected = [
        // `$ref`
        r#"`paths["/secrets"].get.responses.200.content["application/json"].schema` refers to `components.schemas.Secret`, which `x-internal: true` excludes. Exclude the referring part too, or remove the marker from `components.schemas.Secret`."#,
        // A security requirement.
        r#"`paths["/secrets"].get.security[0]` refers to `components.securitySchemes.dashboard`, which `x-internal: true` excludes."#,
        // `$interface`
        r#"`paths["/hidden"].get.responses.200.content["application/json"].schema` refers to `components.interfaces.Hidden`"#,
        // `$includes`
        "`components.interfaces.Person` refers to `components.interfaces.Hidden`",
        // A discriminator mapping.
        "`components.schemas.Shape.discriminator.mapping.square` refers to `components.schemas.Square`",
        // An `$includes` patch that changes an excluded member.
        "`components.interfaces.Derived.members.secret` changes member `secret` of `Base`, which `x-internal: true` excludes at `components.interfaces.Base.members.secret`.",
        // `discriminatorMemberName`
        "`components.interfaces.Dog.discriminatorMemberName` is `kind`, which `x-internal: true` excludes at `components.interfaces.Dog.members.kind`.",
    ];
    for problem in expected {
        assert!(
            error.contains(problem),
            "missing {:?} in:\n{}",
            problem,
            error
        );
    }
    assert!(
        error.starts_with("filtering left 7 problem(s):"),
        "{}",
        error
    );
}

#[test]
fn a_kept_component_that_only_excluded_parts_used_gets_a_warning() {
    let (_, warnings) =
        compile("examples/filter/unused.yml", &excluding(&["x-internal"])).unwrap();
    assert_eq!(
        warnings,
        vec![
            "`components.schemas.Role` is kept, but only excluded parts used it. Exclude it too, or delete it.",
            r#"`components.schemas.Shared` is kept, but only excluded parts used it (`paths["/members"].get`). Exclude it too, or delete it."#,
        ]
    );
}

#[test]
fn fail_on_unused_turns_the_warning_into_an_error() {
    let filter = Filter {
        fail_on_unused: true,
        ..excluding(&["x-internal"])
    };
    let error = error_from("examples/filter/unused.yml", &filter);
    assert!(
        error.contains("2 kept component(s) are used only by excluded parts"),
        "{}",
        error
    );
    assert!(error.contains("components.schemas.Shared"), "{}", error);
    assert!(!error.contains("Unused"), "{}", error);
}

#[test]
fn a_marker_on_a_part_that_cannot_be_removed_alone_is_an_error() {
    let error =
        error_from("examples/filter/misplaced.yml", &excluding(&["x-internal"]));
    assert!(
        error.contains("`components.schemas.List.items` has `x-internal: true`, but it cannot be removed on its own. Put the marker on the enclosing property or schema instead."),
        "{}",
        error
    );
    assert!(
        error.contains("`components.interfaces.Widget.members.name.schema` has `x-internal: true`, but it cannot be removed on its own. Put the marker on the member instead."),
        "{}",
        error
    );
}

#[test]
fn a_marker_on_a_part_that_can_never_be_removed_is_an_error() {
    let error = error_from(
        "examples/filter/unsupported.yml",
        &excluding(&["x-internal"]),
    );
    for part in [
        "tags[0]",
        "servers[0]",
        r#"paths["/widgets"].post.callbacks.created["{$request.body#/url}"].post"#,
        r#"paths["/widgets"].post.responses.200.links.widget"#,
    ] {
        let problem = format!(
            "`{}` has `x-internal: true`, but `--exclude` cannot remove this part.",
            part
        );
        assert!(
            error.contains(&problem),
            "missing {:?} in:\n{}",
            problem,
            error
        );
    }
    assert!(error.contains("left 4 problem(s)"), "{}", error);
}

#[test]
fn stripping_removes_the_key_from_parts_that_can_never_be_removed() {
    assert_compiles_like(
        "examples/filter/unsupported.yml",
        &stripping(&["x-internal"]),
        "examples/filter/unsupported_expected.yml",
    );
}

#[test]
fn a_part_named_like_a_keyword_is_still_checked_for_references() {
    let error = error_from(
        "examples/filter/keyword_names.yml",
        &excluding(&["x-internal"]),
    );
    for part in [
        r#"paths["/widgets"].get.responses.200.content["application/json"].schema"#,
        "components.schemas.Open.properties.default",
        "components.schemas.Open.properties.security.items",
        "components.schemas.Open.properties.x-secret",
        "components.interfaces.Widget.members.example.schema",
    ] {
        let problem = format!("`{}` refers to `components.schemas.Secret`", part);
        assert!(
            error.contains(&problem),
            "missing {:?} in:\n{}",
            problem,
            error
        );
    }
}

#[test]
fn a_misspelled_marker_on_included_additional_members_is_an_error() {
    let error = error_from(
        "examples/filter/misspelled_additional_members.yml",
        &excluding(&["x-internal"]),
    );
    assert!(
        error.contains("`components.interfaces.Derived.additionalMembers` has `x-interal`, but no `--exclude` or `--strip` flag names it."),
        "{}",
        error
    );
}

#[test]
fn a_component_that_a_kept_webhook_uses_is_not_unused() {
    let filter = Filter {
        fail_on_unused: true,
        ..excluding(&["x-internal"])
    };
    let (output, warnings) = compile("examples/filter/webhooks.yml", &filter).unwrap();
    assert!(output.components.schemas.contains_key("Event"));
    assert_eq!(warnings, Vec::<String>::new());
}

#[test]
fn a_marker_beside_a_reference_is_removed_when_its_value_does_not_match() {
    assert_compiles_like(
        "examples/filter/beside_ref.yml",
        &excluding(&["x-stage=beta"]),
        "examples/filter/beside_ref_expected.yml",
    );
}

#[test]
fn dotted_mapping_names_and_percent_encoded_refs_are_checked() {
    let error = error_from(
        "examples/filter/unusual_references.yml",
        &excluding(&["x-internal"]),
    );
    for problem in [
        r#"`components.schemas.Pet.discriminator.mapping.dog` refers to `components.schemas["Dog.v1"]`, which `x-internal: true` excludes."#,
        r#"`components.schemas.Kennel.properties.resident` refers to `components.schemas["Big Dog"]`, which `x-internal: true` excludes."#,
    ] {
        assert!(
            error.contains(problem),
            "missing {:?} in:\n{}",
            problem,
            error
        );
    }
    assert!(error.contains("left 2 problem(s)"), "{}", error);
}

#[test]
fn an_excluded_property_also_leaves_its_schemas_dependent_keywords() {
    assert_compiles_like(
        "examples/filter/dependents.yml",
        &excluding(&["x-internal"]),
        "examples/filter/dependents_expected.yml",
    );
}

#[test]
fn an_x_key_on_a_member_that_no_flag_names_is_an_error() {
    for filter in [Filter::default(), excluding(&["x-audience=staff"])] {
        let error = error_from("examples/filter/split_spec.yml", &filter);
        assert!(
            error.contains("`components.interfaces.Person.members.role` has `x-internal`, but no `--exclude` or `--strip` flag names it."),
            "{}",
            error
        );
    }
}

#[test]
fn an_unknown_key_on_a_member_is_still_an_error_when_filtering() {
    let error = error_message(compile_edited(
        "examples/filter/split_spec.yml",
        "        email:\n          required: true",
        "        email:\n          requird: true",
        &excluding(&["x-internal"]),
    ));
    assert!(error.contains("unknown field `requird`, expected one of `required`, `mutable`, `initializable`, `schema`"), "{}", error);
}

#[test]
fn a_filter_that_matches_nothing_leaves_every_existing_example_unchanged() {
    let examples = [
        "examples/example.yml",
        "examples/long_example.yml",
        "examples/oneof_example.yml",
        "examples/example_nullable_fields.yml",
        "examples/include_files/base.yml",
    ];
    let filter = Filter {
        exclude: vec!["x-nothing".parse().unwrap()],
        strip: vec!["x-nothing".parse().unwrap()],
        fail_on_unused: true,
    };
    for example in examples {
        let (output, warnings) = compile(example, &filter).unwrap();
        assert_eq!(output, compile_unfiltered(example), "{}", example);
        assert_eq!(warnings, Vec::<String>::new());
    }
}

/// Compile `split_spec.yml` with the marker on `role` changed to `marker`.
fn compile_role_marker(
    marker: &str,
    filter: &Filter,
) -> Result<(OpenApi, Vec<String>)> {
    compile_edited(
        "examples/filter/split_spec.yml",
        "        role:\n          x-internal: true\n",
        &format!("        role:\n          {}\n", marker),
        filter,
    )
}

#[test]
fn a_bare_exclude_rejects_a_value_that_is_not_a_boolean() {
    for (value, found) in [
        (r#""true""#, r#"the string "true""#),
        ("yes", r#"the string "yes""#),
        ("1", "the number 1"),
        ("null", "null"),
        ("", "null"),
        ("[true]", "the list [true]"),
        ("{a: true}", r#"the mapping {"a":true}"#),
    ] {
        let error = error_message(compile_role_marker(
            &format!("x-internal: {}", value),
            &excluding(&["x-internal"]),
        ));
        assert_eq!(
            error,
            format!(
                "filtering left 1 problem(s):\n  - `components.interfaces.Person.members.role` sets `x-internal` to {}, but `--exclude x-internal` accepts only `true` or `false`. Write `x-internal: true` to remove this part, or `x-internal: false` to keep it.",
                found
            )
        );
    }
}

#[test]
fn a_bare_exclude_accepts_booleans() {
    for (value, is_kept) in [
        ("true", false),
        ("True", false),
        ("false", true),
        ("False", true),
    ] {
        let (output, _) = compile_role_marker(
            &format!("x-internal: {}", value),
            &excluding(&["x-internal"]),
        )
        .unwrap();
        let text = yaml(&output);
        assert_eq!(text.contains("role:"), is_kept, "{}:\n{}", value, text);
        assert!(!text.contains("x-internal"), "{}", text);
    }
}

#[test]
fn every_bad_marker_value_is_reported_at_once() {
    let error = error_from(
        "examples/filter/bad_values.yml",
        &excluding(&["x-internal"]),
    );
    let parts = [
        "tags[0]",
        r#"paths["/widgets"].get"#,
        r#"paths["/widgets"].get.parameters[0]"#,
        r#"paths["/widgets"].get.parameters[1]"#,
        r#"paths["/widgets"].get.responses.200.headers.X-Count"#,
        r#"paths["/widgets"].get.responses.200.content["application/json"].schema"#,
        r#"paths["/widgets"].get.responses.404"#,
        "components.parameters.Offset",
        "components.responses.Gone",
        "components.headers.X-Trace",
        "components.securitySchemes.dashboard",
        "components.schemas.Name",
        "components.schemas.Person.properties.name",
        "components.schemas.Person.properties.age",
        "components.schemas.Pet.oneOf[0]",
        "components.schemas.Pet.allOf[0]",
        "components.schemas.Pet.anyOf[0]",
        "components.schemas.Pet.anyOf[1]",
        "components.schemas.List.items",
        "components.interfaces.Widget",
        "components.interfaces.Widget.members.id",
        "components.interfaces.Widget.members.size",
        "components.interfaces.Widget.members.size.schema",
        "components.interfaces.Widget.additionalMembers",
        "components.interfaces.Derived.members.size",
        "components.interfaces.Animal.oneOf[0]",
        // From an included file.
        "components.interfaces.Gadget.members.cost",
    ];
    for part in parts {
        let problem = format!("  - `{}` sets `x-internal` to ", part);
        assert!(
            error.contains(&problem),
            "missing {:?} in:\n{}",
            problem,
            error
        );
    }
    for advice in [
        "`--exclude` cannot remove this part. Remove the marker.",
        "This part cannot be removed on its own. Put the marker on the enclosing property or schema instead.",
        "This part cannot be removed on its own. Put the marker on the member instead.",
    ] {
        assert!(error.contains(advice), "missing {:?} in:\n{}", advice, error);
    }
    let header = format!("filtering left {} problem(s):", parts.len());
    assert!(error.starts_with(&header), "{}", error);
}

#[test]
fn stripping_alone_accepts_any_marker_value() {
    let (output, _) = compile(
        "examples/filter/bad_values.yml",
        &stripping(&["x-internal"]),
    )
    .unwrap();
    let text = yaml(&output);
    assert!(!text.contains("x-internal"), "{}", text);
    assert!(text.contains("cost:"), "{}", text);
}

#[test]
fn excluding_a_named_value_keeps_a_part_with_any_other_value() {
    for value in ["customer", "yes", "1", "null"] {
        let (output, _) = compile_role_marker(
            &format!("x-internal: {}", value),
            &Filter {
                strip: vec!["x-internal".parse().unwrap()],
                ..excluding(&["x-internal=staff"])
            },
        )
        .unwrap();
        assert!(yaml(&output).contains("role:"), "{}", value);
    }
}

#[test]
fn bare_and_named_values_of_one_key_work_together() {
    let filter = excluding(&["x-internal", "x-internal=staff", "x-internal=2"]);
    for (value, is_kept) in [
        ("true", false),
        ("staff", false),
        ("2", false),
        ("false", true),
    ] {
        let (output, _) =
            compile_role_marker(&format!("x-internal: {}", value), &filter).unwrap();
        assert_eq!(yaml(&output).contains("role:"), is_kept, "{}", value);
    }
    let error = error_message(compile_role_marker("x-internal: customer", &filter));
    assert!(
        error.contains(r#"sets `x-internal` to the string "customer", but `--exclude x-internal` accepts only `true` or `false`, and other flags accept only `"staff"`, `2`."#),
        "{}",
        error
    );
}

#[test]
fn excluding_the_value_true_by_name_is_the_same_as_a_bare_exclude() {
    let error = error_message(compile_role_marker(
        "x-internal: yes",
        &excluding(&["x-internal=true"]),
    ));
    assert!(error.contains(r#"to the string "yes""#), "{}", error);
}

#[test]
fn a_bad_value_is_reported_even_when_another_marker_excludes_the_part() {
    let error = error_message(compile_role_marker(
        "x-internal: yes\n          x-stage: beta",
        &excluding(&["x-stage=beta", "x-internal"]),
    ));
    assert!(error.contains(r#"to the string "yes""#), "{}", error);
}

#[test]
fn marker_keys_must_start_with_x() {
    assert!("internal".parse::<MarkerKey>().is_err());
    assert!("internal".parse::<Exclusion>().is_err());
    assert!("x-".parse::<MarkerKey>().is_err());
    assert!("x-internal".parse::<MarkerKey>().is_ok());
}

#[test]
fn an_exclusion_value_defaults_to_true_and_is_read_as_yaml() {
    assert_eq!(
        "x-internal".parse::<Exclusion>().unwrap().to_string(),
        "x-internal: true"
    );
    assert_eq!(
        "x-stage=beta".parse::<Exclusion>().unwrap().to_string(),
        "x-stage: beta"
    );
    assert_eq!(
        "x-level=2".parse::<Exclusion>().unwrap().to_string(),
        "x-level: 2"
    );
    assert!("x-stage=".parse::<Exclusion>().is_err());
}

// Ported from the tests of fdy's `split_spec.mts`, which this feature
// replaces.

#[test]
fn the_public_spec_has_no_internal_operation_schema_or_field() {
    let (output, warnings) = compile(
        "examples/filter/split_spec.yml",
        &excluding(&["x-internal"]),
    )
    .unwrap();
    assert_eq!(output.paths.keys().collect::<Vec<_>>(), vec!["/user"]);
    assert!(!output.components.schemas.contains_key("Member"));
    let person = serde_yaml::to_string(&output.components.schemas["Person"]).unwrap();
    assert!(person.contains("email:"));
    assert!(!person.contains("role:"));
    assert_eq!(warnings, Vec::<String>::new());
}

#[test]
fn the_internal_spec_has_every_operation_and_field_without_markers() {
    let (output, _) = compile(
        "examples/filter/split_spec.yml",
        &stripping(&["x-internal"]),
    )
    .unwrap();
    assert_eq!(
        output.paths.keys().collect::<Vec<_>>(),
        vec!["/members", "/user"]
    );
    let text = yaml(&output);
    assert!(text.contains("role:"));
    assert!(text.contains("Member:"));
    assert!(!text.contains("x-internal"));
}

#[test]
fn an_excluded_property_also_leaves_its_schemas_required_list() {
    // Covered in full by `schemas.yml`; this is the splitter's own case.
    let (output, _) =
        compile("examples/filter/schemas.yml", &excluding(&["x-internal"])).unwrap();
    let thing = serde_yaml::to_string(&output.components.schemas["Thing"]).unwrap();
    assert!(thing.contains("required:\n- id\n"), "{}", thing);
}

#[test]
fn an_example_value_is_the_same_with_and_without_filtering() {
    let (filtered, _) = compile(
        "examples/filter/split_spec.yml",
        &stripping(&["x-internal"]),
    )
    .unwrap();
    let unfiltered = compile_edited(
        "examples/filter/split_spec.yml",
        "x-internal: true",
        "x-unused-in-test: true",
        &stripping(&["x-unused-in-test"]),
    )
    .unwrap()
    .0;
    assert_eq!(filtered, unfiltered);
    // serde_yaml 0.9.25 and later quote it, so YAML 1.2 parsers read a string.
    assert!(
        yaml(&filtered).contains("example: '00001'"),
        "{}",
        yaml(&filtered)
    );
}

#[test]
fn a_correctly_marked_spec_has_no_problems() {
    let (_, warnings) = compile(
        "examples/filter/split_spec.yml",
        &excluding(&["x-internal"]),
    )
    .unwrap();
    assert_eq!(warnings, Vec::<String>::new());
}

#[test]
fn forgetting_to_mark_an_operation_that_uses_an_internal_schema_is_an_error() {
    let error = error_message(compile_edited(
        "examples/filter/split_spec.yml",
        "    get:\n      x-internal: true\n",
        "    get:\n",
        &excluding(&["x-internal"]),
    ));
    assert!(
        error.contains(
            "refers to `components.schemas.Member`, which `x-internal: true` excludes"
        ),
        "{}",
        error
    );
}

#[test]
fn forgetting_to_mark_a_schema_that_only_internal_operations_use_gets_a_warning() {
    let (_, warnings) = compile_edited(
        "examples/filter/split_spec.yml",
        "    Member:\n      x-internal: true\n",
        "    Member:\n",
        &excluding(&["x-internal"]),
    )
    .unwrap();
    assert_eq!(
        warnings,
        vec![
            r#"`components.schemas.Member` is kept, but only excluded parts used it (`paths["/members"].get`). Exclude it too, or delete it."#
        ]
    );
}

#[test]
fn a_public_operation_that_uses_an_internal_schema_is_an_error() {
    let error = error_message(compile_edited(
        "examples/filter/split_spec.yml",
        "$interface: Person",
        "$ref: \"#/components/schemas/Member\"",
        &excluding(&["x-internal"]),
    ));
    assert!(
        error.contains(r#"`paths["/user"].get.responses.200.content["application/json"].schema` refers to `components.schemas.Member`, which `x-internal: true` excludes."#),
        "{}",
        error
    );
}
