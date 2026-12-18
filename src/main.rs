//! `openapi-interfaces`: Generate GET, POST, PUT and Merge Patch versions of an
//! interface.
//!
//! This is an experimental CLI tool.

#![warn(missing_docs, clippy::missing_docs_in_private_items)]

use anyhow::{Context, Result};
use clap::Parser;
use log::{debug, trace};
use std::{fs::File, io, path::PathBuf, process};

mod openapi;
mod parse_error;

use openapi::{
    endpoints::{Compiled, ExtensionFlags, ExtensionKey},
    OpenApi, Scope,
};

use crate::openapi::included_files::resolve_included_files;

/// Command-line options.
#[derive(Debug, Parser)]
#[command(
    version,
    about = "Update OpenAPI schema with POST, PUT, etc., specific types"
)]
struct Opt {
    /// Input file in YAML format.
    input: PathBuf,

    /// Optional output file name. Defaults to standard output.
    #[arg(short = 'o', long = "out-file")]
    output: Option<PathBuf>,

    /// Do not introduce `type: "null"` in the output. Instead, use `nullable:
    /// true` and set `openapi: "3.0.0"` in the output.
    #[arg(long = "use-nullable-for-merge-patch", alias = "avoid-type-null")]
    use_nullable_for_merge_patch: bool,

    /// Keep only the endpoints that have `KEY: true`, and the components and tags
    /// that they use. Also removes KEY from the output. KEY must start with `x-`.
    #[arg(long = "filter-by-extension", value_name = "KEY")]
    filter_by_extension: Option<ExtensionKey>,

    /// Keep every endpoint, and remove only KEY from the output. KEY must start
    /// with `x-`. May be repeated.
    #[arg(long = "remove-extension", value_name = "KEY")]
    remove_extensions: Vec<ExtensionKey>,
}

/// Main entry point. Really just a wrapper for `run` which sets up logging and
/// prints errors.
fn main() {
    env_logger::init();

    let opt = Opt::parse();
    debug!("Command-line options: {:?}source", opt);
    if let Err(err) = run(&opt) {
        eprintln!("ERROR: {}", err);
        let mut next_source = err.source();
        while let Some(source) = next_source {
            eprintln!("  caused by: {}", source);
            next_source = source.source();
        }
        process::exit(1);
    }
}

/// Our real entry point.
fn run(opt: &Opt) -> Result<()> {
    let mut openapi = OpenApi::from_path(&opt.input)?;
    let mut scope = Scope::default();
    if !openapi.supports_type_null() || opt.use_nullable_for_merge_patch {
        // We don't support `type: "null"`, so don't introduce it.
        scope.use_nullable_for_merge_patch = true;
    }
    trace!("Parsed: {:#?}", openapi);
    resolve_included_files(&mut openapi, &opt.input)?;
    trace!("With includes: {:#?}", openapi);
    let flags = ExtensionFlags {
        filter_by_extension: opt.filter_by_extension.clone(),
        remove_extensions: opt.remove_extensions.clone(),
    };
    let Compiled { api, warnings } = openapi.transpile_endpoints(&flags, &scope)?;
    for warning in warnings {
        eprintln!("WARNING: {}", warning);
    }
    if let Some(output_path) = &opt.output {
        let mut out = File::create(output_path)
            .with_context(|| format!("could not create {}", output_path.display()))?;
        api.to_writer(&mut out)?;
    } else {
        let out = io::stdout();
        api.to_writer(&mut out.lock())?;
    }
    Ok(())
}

/// Tests for the command-line options.
#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn filter_by_extension_is_allowed_once_and_remove_extension_is_repeatable() {
        let parse = |flag: &str| {
            Opt::try_parse_from([
                "openapi-interfaces",
                "a.yml",
                flag,
                "x-a",
                flag,
                "x-b",
            ])
        };
        let error = parse("--filter-by-extension").unwrap_err();
        assert_eq!(error.kind(), clap::error::ErrorKind::ArgumentConflict);
        assert_eq!(
            parse("--remove-extension").unwrap().remove_extensions.len(),
            2
        );
    }
}
