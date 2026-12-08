use std::{borrow::Cow, fs};

use dialoguer::Confirm;
use toml_edit::ser::to_string_pretty;

use crate::{
  cli::InitFn,
  logger::theme::SATHEME,
  manifest::{BundleProject, CWD, SacToml, error::ErrorLogger},
  printerrlog, printlog,
};

pub fn handle(init: InitFn) {
  printlog!(debug "sac init: {init:?}");
  let mut toml = SacToml::default();

  printlog!(debug "default toml: {toml:?}");
  if init.name.is_empty() {
    printerrlog!(-1 "At least one name has to be mentioned");
  }

  if init.lib {
    toml.bundle = BundleProject::Library {
      exclude: vec![],
      include: vec![],
      prepack: None,
    };
  }

  toml.project.platforms = init.targets;

  let mut buf = CWD.get().else_ice("Unable to fetch CWD").clone();

  printlog!(debug "cwd: {buf:?}");
  for name in init.name {
    buf.push(&name);

    if fs::exists(&buf).else_emit_error("Checking if directory exists errored out") {
      Confirm::with_theme(&*SATHEME)
        .with_prompt(format!("Delete directory ({name})?"))
        .show_default(true)
        .default(true)
        .interact()
        .else_emit_error("Required prompt was cancelled")
        .else_emit_error("Cancelling as directory removal was disallowed");

      fs::remove_dir_all(&buf)
        .else_emit_error(format_args!("Failure to delete directory `{name}`"));
    }
    fs::create_dir_all(&buf).else_emit_error(format_args!("Failure to create directory `{name}`"));

    printlog!(log "Initializing {name}");

    toml.project.name = Cow::Owned(name);

    // Write the sac.toml
    {
      buf.push("sac.toml");
      let toml = to_string_pretty(&toml).else_ice("Unable to serialize toml");
      fs::write(&buf, toml).else_emit_error("Unable to write");
      buf.pop();
    }

    // Create the `src`
    {
      buf.push("src");
      fs::create_dir_all(&buf).else_emit_error("Unable to create src directory");

      if init.lib {
        buf.push("lib.sac");
        fs::write(&buf, []).else_emit_error("Unable to write lib.sac");
      } else {
        buf.push("main.sac");
        fs::write(&buf, include_bytes!("init.sac")).else_emit_error("Unable to write main.sac");
      }
      buf.pop();

      buf.pop();
    }

    printlog!(done "Initialized");

    buf.pop();
  }
}
