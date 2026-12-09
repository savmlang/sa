use indicatif::{ProgressBar, ProgressStyle};

use crate::{logger::PROGRESS, manifest::error::ErrorLogger};

pub fn progressbar(len: u64) -> ProgressBar {
  PROGRESS
    .1
    .add(ProgressBar::new(len).with_style(progress_style()))
}

pub fn progressbar_download(len: u64) -> ProgressBar {
  PROGRESS
    .1
    .add(ProgressBar::new(len).with_style(progress_style_download()))
}

pub fn spinner() -> ProgressBar {
  let pb = PROGRESS
    .1
    .add(ProgressBar::new_spinner().with_style(spinner_style()));

  let weak = pb.downgrade();
  _ = PROGRESS.0.send(weak);

  pb
}

fn progress_style() -> ProgressStyle {
  ProgressStyle::with_template(
    "{elapsed:>12.blue.bold} {msg} {wide_bar:.blue/cyan} {pos:>5}/{len:5}",
  )
  .else_ice("Invalid Progressbar Template")
}

fn progress_style_download() -> ProgressStyle {
  ProgressStyle::with_template(
    "{elapsed:>12.blue.bold} {wide_bar:.green/cyan} {binary_bytes:>6}/{binary_total_bytes} {msg}",
  )
  .else_ice("Invalid Progressbar Template")
}

fn spinner_style() -> ProgressStyle {
  ProgressStyle::with_template("{elapsed:>12.blue.bold} {spinner:.cyan} {wide_msg}")
    .else_ice("Invalid Spinner Template")
}
