use std::{borrow::Cow, fs};

use dialoguer::Confirm;
use toml_edit::ser::to_string_pretty;

use crate::{
  cli::InitFn,
  exescript,
  logger::theme::SATHEME,
  manifest::{BundleProject, CWD_STORE, SacToml, error::ErrorLogger},
  printerrlog, printlog,
};

use core::include_bytes as i;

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
    };
  }

  toml.project.platforms = init.targets;

  CWD_STORE.with(|x| {
    let mut buf = x.get();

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
      fs::create_dir_all(&buf)
        .else_emit_error(format_args!("Failure to create directory `{name}`"));

      printlog!(info "Initializing {name}");

      toml.project.name = Cow::Owned(name);

      // Write the sac.toml
      {
        buf.push("sac.toml");
        let toml = to_string_pretty(&toml).else_ice("Unable to serialize toml");
        fs::write(&buf, toml).else_emit_error("Unable to write");
        buf.pop();
      }

      // Create the `src`
      exescript! {
        buf

        file ".gitignore" i!("gitignore");

        dir "src";
          if init.lib => file "lib.sac" "";
          if !init.lib => file "main.sac" i!("init.sac");
        enddir;

        if init.lib => {
          dir "libs";
            file "README.md" "# Native Libraries Here\nDo not delete this directory even if there are no Native Libraries in use";
          enddir;
        };

        dir "scripts";
          if init.lib => file "prepack.ps1" i!("scripts/prepack.ps1");
          file "build.ps1" i!("scripts/build.ps1");

          dir "host";
            file "sac.psm1" i!("scripts/host/sac.psm1");
            file "win32.psm1" i!("scripts/host/win32.psm1");
            file "linux.psm1" i!("scripts/host/linux.psm1");
            file "macos.psm1" i!("scripts/host/macos.psm1");
            file "compiler.psm1" i!("scripts/host/compiler.psm1");
            file "icompiler.psm1" i!("scripts/host/icompiler.psm1");
          enddir;

          if init.lib => {
            dir "compile";
              file "compile.psm1" i!("scripts/compile/compile.psm1");

              dir "win32";
                file "x64.psm1" i!("scripts/compile/win32/x64.psm1");
                file "x86.psm1" i!("scripts/compile/win32/x86.psm1");
                file "arm64.psm1" i!("scripts/compile/win32/arm64.psm1");
              enddir;

              dir "linux";
                file "x64.psm1" i!("scripts/compile/linux/x64.psm1");
                file "x86.psm1" i!("scripts/compile/linux/x86.psm1");
                file "arm64.psm1" i!("scripts/compile/linux/arm64.psm1");
                file "armv7.psm1" i!("scripts/compile/linux/armv7.psm1");
                file "riscv64gc.psm1" i!("scripts/compile/linux/riscv64gc.psm1");
                file "ppc64le.psm1" i!("scripts/compile/linux/ppc64le.psm1");
              enddir;

              dir "macos";
                file "arm64.psm1" i!("scripts/compile/macos/arm64.psm1");
              enddir;
            enddir;
          };
        enddir;
      }

      printlog!(done "Initialized");

      buf.pop();
    }
  });
}
