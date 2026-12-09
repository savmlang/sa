use std::sync::atomic::Ordering;

use argh::FromArgs;

use crate::{
  logger::VERBOSE,
  manifest::{Platform, error::ErrorLogger, process_cwd, set_cwd},
};

pub mod target;

mod init;

#[derive(FromArgs, PartialEq, Debug)]
/// The SaSM CLI, Compiler, Build Orchestrator and Package Manager
pub struct SacRoot {
  #[argh(switch, short = 'v')]
  /// verbose output
  pub verbose: bool,

  #[argh(option, short = 'p', default = "String::from(\".\")")]
  /// path to the cwd
  pub path: String,

  #[argh(subcommand)]
  pub command: Command,
}

#[derive(FromArgs, PartialEq, Debug)]
#[argh(subcommand)]
pub enum Command {
  Init(InitFn),
  Add(AddFn),
  Remove(RemoveFn),
  Build(BuildFn),
  Package(PackageFn),
}

#[derive(FromArgs, PartialEq, Debug)]
#[argh(subcommand, name = "init")]
/// Initialize a new project in the path provided
pub struct InitFn {
  #[argh(switch)]
  /// initialize as library projects
  pub r#lib: bool,

  #[argh(option, short = 't', from_str_fn(target::check))]
  /// targets to intend the dependency for
  pub targets: Vec<Platform<'static>>,

  #[argh(positional, from_str_fn(validate))]
  /// names of projects
  pub name: Vec<String>,
}

#[derive(FromArgs, PartialEq, Debug)]
#[argh(subcommand, name = "add")]
/// Adds packages
pub struct AddFn {
  #[argh(option, short = 'i')]
  /// point to the package index to be used
  pub index: String,

  #[argh(option, short = 't', from_str_fn(target::check))]
  /// the targets to build the dependency for
  pub targets: Vec<Platform<'static>>,

  #[argh(positional, from_str_fn(validate))]
  /// names of packages to add
  pub name: Vec<String>,
}

#[derive(FromArgs, PartialEq, Debug)]
#[argh(subcommand, name = "remove")]
/// Removes packages from the project
pub struct RemoveFn {
  #[argh(positional, from_str_fn(validate))]
  /// names of packages to remove
  pub name: Vec<String>,
}

#[derive(FromArgs, PartialEq, Debug)]
#[argh(subcommand, name = "build")]
/// Builds the SaSM binary project
pub struct BuildFn {
  #[argh(switch, short = 'r')]
  /// use release optimization
  pub release: bool,

  #[argh(option, short = 't', from_str_fn(target::check))]
  /// the targets to build for
  pub targets: Vec<Platform<'static>>,
}

#[derive(FromArgs, PartialEq, Debug)]
#[argh(subcommand, name = "package")]
/// Builds the SaSM library and produces a `.zip` artifact
pub struct PackageFn {}

fn validate(name: &str) -> Result<String, String> {
  let vals = b"abcdefghijklmnopqrstuvwxyz0123456789_";

  if name.len() < 3 {
    return Err(format!("Package name is too short"));
  }

  let valid = name.chars().fold(true, |x, i| {
    x && vals.contains(&((i as u32).min(255) as u8))
  });

  if !valid {
    return Err(format!("Package name can only contain a-z, _, 0-9"));
  }

  Ok(name.to_string())
}

pub fn init() {
  let cli: SacRoot = argh::from_env();
  if cli.verbose {
    VERBOSE.store(true, Ordering::Relaxed);
  }
  _ = set_cwd(process_cwd(&cli.path).else_emit_error("Invalid path provided"));

  match cli.command {
    Command::Init(init) => init::handle(init),
    _ => {}
  }
}
