// SaC exescript to make fs writing faster

use std::{fmt::Debug, path::Path};

pub trait PathLike: AsRef<Path> + Debug {}

#[macro_export]
macro_rules! exescript {
  ($cwd:ident $($rest:tt)*) => {{
    exescript!(@step $cwd; $($rest)*);
  }};

  // nothing left
  (@step $cwd:ident;) => {};

  // enddir;
  (@step $cwd:ident; enddir; $($rest:tt)*) => {
    $cwd.pop();

    exescript!(@step $cwd; $($rest)*);
  };

  // dir "src";
  (@step $cwd:ident; dir $path:expr; $($rest:tt)*) => {
    $cwd.push($path);
    ::std::fs::create_dir_all(&$cwd).else_emit_error(format_args!("Unable to create directory: `{}`", $path));

    exescript!(@step $cwd; $($rest)*);
  };

  // file "Cargo.toml" "content";
  (@step $cwd:ident; file $path:literal $data:expr; $($rest:tt)*) => {
    $cwd.push($path);
    ::std::fs::write(&$cwd, $data).else_emit_error(concat!("Unable to write file: `", $path, "`"));
    $cwd.pop();

    exescript!(@step $cwd; $($rest)*);
  };

  // if cond => file "Cargo.toml" "content";
  (@step $cwd:ident; if $cond:expr_2021 => file $path:literal $data:expr; $($rest:tt)*) => {
    if $cond {
      exescript!(@step $cwd; file $path $data;);
    }

    exescript!(@step $cwd; $($rest)*);
  };

  // if cond => dir "path";
  (@step $cwd:ident; if $cond:expr_2021 => dir $path:expr; $($rest:tt)*) => {
    if $cond {
      exescript!(@step $cwd; dir $path;);
    }

    exescript!(@step $cwd; $($rest)*);
  };

  // if cond => enddir;
  (@step $cwd:ident; if $cond:expr => enddir; $($rest:tt)*) => {
    if $cond {
      exescript!(@step $cwd; enddir;);
    }

    exescript!(@step $cwd; $($rest)*);
  };

  // if cond => {
  //  Actual rust
  // }
  (@step $cwd:ident; if $cond:expr => { $($run:tt)* }; $($rest:tt)*) => {
    if $cond {
      exescript!(@step $cwd; $($run)*);
    }

    exescript!(@step $cwd; $($rest)*);
  };
}
