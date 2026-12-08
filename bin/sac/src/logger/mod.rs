use dialoguer::console::style;
use indicatif::{MultiProgress, WeakProgressBar};
use std::{
  fmt::Display,
  hint::cold_path,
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
  PROGRESS.1.suspend(|| {
    if VERBOSE.load(Ordering::Relaxed) {
      cold_path();
      let styled = style("   DBG").dim();
      println!("{styled} {m}");
    }
  });
}

pub fn log<T: Display>(m: T) {
  PROGRESS.1.suspend(|| {
    let styled = style("  INFO").blue().bold();
    println!("{styled} {m}");
  });
}

pub fn done<T: Display>(m: T) {
  PROGRESS.1.suspend(|| {
    let styled = style("  DONE").green().bold();
    println!("{styled} {m}");
  });
}

pub fn build<T: Display>(m: T) {
  PROGRESS.1.suspend(|| {
    let styled = style(" BUILD").magenta().bold();
    println!("{styled} {m}");
  });
}

pub fn warn<T: Display>(m: T) {
  PROGRESS.1.suspend(|| {
    let styled = style("  WARN").yellow().bold();
    eprintln!("{styled} {m}");
  });
}

pub fn err<T: Display>(m: T) {
  PROGRESS.1.suspend(|| {
    let styled = style("   ERR").red().bold();
    eprintln!("{styled} {}", style(m).red());
  });
}

pub fn ice<T: Display>(m: T) {
  PROGRESS.1.suspend(|| {
    let styled = style("  ICE").red().bold();
    eprintln!("{}", style("-------------------------------").red().bold());
    eprintln!("{styled} {}", style("INTERNAL COMPILER ERROR").red().bold());
    eprintln!();
    eprintln!("{}", style(m).red());
    eprintln!();
    eprintln!("Create an issue to resolve");
    eprintln!("{}", style("-------------------------------").red().bold());
  });
}
