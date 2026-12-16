//! `openapi-interfaces`: Generate GET, POST, PUT and Merge Patch versions of an
//! interface.
//!
//! This is an experimental CLI tool.

#![warn(missing_docs, clippy::missing_docs_in_private_items)]

use anyhow::{Context, Result};
use log::{debug, trace};
use std::{fs::File, io, path::PathBuf, process};
use structopt::StructOpt;

mod openapi;
mod parse_error;

use openapi::{
    filter::{Exclusion, Filter, MarkerKey},
    OpenApi, Scope, Transpile,
};

use crate::openapi::included_files::resolve_included_files;

/// Command-line options.
#[derive(Debug, StructOpt)]
#[structopt(about = "Update OpenAPI schema with POST, PUT, etc., specific types")]
struct Opt {
    /// Input file in YAML format.
    input: PathBuf,

    /// Optional output file name. Defaults to standard output.
    #[structopt(short = "o", long = "out-file")]
    output: Option<PathBuf>,

    /// Do not introduce `type: "null"` in the output. Instead, use `nullable:
    /// true` and set `openapi: "3.0.0"` in the output.
    #[structopt(long = "use-nullable-for-merge-patch", alias = "avoid-type-null")]
    use_nullable_for_merge_patch: bool,

    /// Remove every part marked with KEY, or with KEY=VALUE. VALUE defaults to
    /// `true`. With KEY alone, any marker value except `true` and `false` is an
    /// error. KEY must start with `x-`. May be repeated.
    #[structopt(long = "exclude", value_name = "KEY[=VALUE]", number_of_values = 1)]
    exclude: Vec<Exclusion>,

    /// Keep every part marked with KEY, and remove only the KEY. KEY must start
    /// with `x-`. May be repeated.
    #[structopt(long = "strip", value_name = "KEY", number_of_values = 1)]
    strip: Vec<MarkerKey>,

    /// Fail, instead of warning, when a kept component was used only by parts
    /// that `--exclude` removed.
    #[structopt(long = "fail-on-unused")]
    fail_on_unused: bool,
}

/// Main entry point. Really just a wrapper for `run` which sets up logging and
/// prints errors.
fn main() {
    env_logger::init();

    let opt = Opt::from_args();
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
    let filter = Filter {
        exclude: opt.exclude.clone(),
        strip: opt.strip.clone(),
        fail_on_unused: opt.fail_on_unused,
    };
    for warning in openapi.apply_filter(&filter)? {
        eprintln!("WARNING: {}", warning);
    }
    let transpiled = openapi.transpile(&scope)?;
    if let Some(output_path) = &opt.output {
        let mut out = File::create(output_path)
            .with_context(|| format!("could not create {}", output_path.display()))?;
        transpiled.to_writer(&mut out)?;
    } else {
        let out = io::stdout();
        transpiled.to_writer(&mut out.lock())?;
    }
    Ok(())
}
