#![recursion_limit = "1024"]

pub mod cli;
pub mod compiler;
pub mod dependency;
pub mod exescript;
pub mod logger;
pub mod manifest;
pub mod packager;
pub mod tooling;

fn main() {
  cli::init();
}
