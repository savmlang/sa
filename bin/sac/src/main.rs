pub mod cli;
pub mod compiler;
pub mod dependency;
pub mod logger;
pub mod manifest;
pub mod packager;
pub mod tooling;

fn main() {
  cli::init();
}
