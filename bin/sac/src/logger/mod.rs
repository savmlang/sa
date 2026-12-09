use dialoguer::console::style;
use indicatif::{MultiProgress, WeakProgressBar};
use std::{
  fmt::Display,
  sync::{
    LazyLock,
    atomic::{AtomicBool, Ordering},
    mpsc::{Sender, channel},
  },
  thread::{self, sleep},
  time::Duration,
};

pub mod progress;
pub mod theme;

pub static VERBOSE: AtomicBool = AtomicBool::new(false);
pub static PROGRESS: LazyLock<(Sender<WeakProgressBar>, MultiProgress)> = LazyLock::new(|| {
  let (tx, rx) = channel::<WeakProgressBar>();
  thread::spawn(move || {
    let mut data = vec![];
    loop {
      if data.is_empty() {
        let Ok(first) = rx.recv() else {
          break;
        };
        data.push(first);
      } else {
        for d in rx.try_iter() {
          data.push(d);
        }
      }

      let mut len = data.len();
      while len > 0 {
        let idx = len - 1;
        if let Some(x) = data[idx].upgrade() {
          x.tick();
        } else {
          data.swap_remove(idx);
        }

        len -= 1;
      }

      sleep(Duration::from_millis(50));
    }
  });

  (tx, MultiProgress::new())
});

#[macro_export]
macro_rules! printlog {
  ($op:ident $($x:tt)*) => {
    {
      let c = |f: &mut ::std::fmt::Formatter<'_>| write!(f, $($x)*);
      $crate::logger::$op($crate::logger::LazyExec(c))
    }
  };
}

#[macro_export]
macro_rules! printerrlog {
  ($code:literal $($x:tt)*) => {
    {
      let c = |f: &mut ::std::fmt::Formatter<'_>| write!(f, $($x)*);
      $crate::logger::err($crate::logger::LazyExec(c));
      ::std::process::exit($code)
    }
  };
}

pub struct LazyExec<F>(pub F)
where
  F: Fn(&mut std::fmt::Formatter<'_>) -> std::fmt::Result;

impl<F> std::fmt::Display for LazyExec<F>
where
  F: Fn(&mut std::fmt::Formatter<'_>) -> std::fmt::Result,
{
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    (self.0)(f)
  }
}

pub fn debug<T: Display>(m: T) {
  if VERBOSE.load(Ordering::Relaxed) {
    debug_inner(m);
  }
}

#[cold]
#[inline(never)]
fn debug_inner<T: Display>(m: T) {
  PROGRESS.1.suspend(|| {
    let styled = style("Debug").dim();
    println!("{styled:>12} {m}");
  });
}

pub fn info<T: Display>(m: T) {
  PROGRESS.1.suspend(|| {
    let styled = style("Info").blue().bold();
    println!("{styled:>12} {m}");
  });
}

pub fn log<T: Display>(m: T) {
  PROGRESS.1.suspend(|| {
    let styled = style("Log").green().bold();
    println!("{styled:>12} {m}");
  });
}

pub fn done<T: Display>(m: T) {
  PROGRESS.1.suspend(|| {
    let styled = style("Done").green().bold();
    println!("{styled:>12} {m}");
  });
}

pub fn build<T: Display>(m: T) {
  PROGRESS.1.suspend(|| {
    let styled = style("Build").magenta().bold();
    println!("{styled:>12} {m}");
  });
}

pub fn warn<T: Display>(m: T) {
  PROGRESS.1.suspend(|| {
    let styled = style("Warn").yellow().bold();
    eprintln!("{styled:>12} {m}");
  });
}

pub fn err<T: Display>(m: T) {
  PROGRESS.1.suspend(|| {
    let styled = style("Error").red().bold();
    eprintln!("{styled:>12} {}", style(m).red());
  });
}

pub fn ice<T: Display>(m: T) {
  PROGRESS.1.suspend(|| {
    let styled = style("ICE").red().bold();
    eprintln!("{}", style("-------------------------------").red().bold());
    eprintln!(
      "{styled:>12} {}",
      style("INTERNAL COMPILER ERROR").red().bold()
    );
    eprintln!();
    eprintln!("{}", style(m).red());
    eprintln!();
    eprintln!("Create an issue to resolve");
    eprintln!("{}", style("-------------------------------").red().bold());
  });
}
