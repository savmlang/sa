use std::{
  borrow::Cow,
  cell::Cell,
  collections::HashMap,
  env::current_dir,
  fmt::Debug,
  ops::Deref,
  path::{Path, PathBuf},
  sync::OnceLock,
};

use serde::{
  Deserialize, Serialize,
  de::{Error, Unexpected},
};

use crate::{cli::target, manifest::error::ErrorLogger};

pub mod error;
pub mod store;

static CWD: OnceLock<PathBuf> = OnceLock::new();

thread_local! {
  pub static CWD_STORE: CwdManager = CwdManager(Cell::new(Some(CWD.get().else_ice("Unable to cache CWD").clone())));
}

pub struct CwdManager(pub Cell<Option<PathBuf>>);

impl CwdManager {
  pub fn get<'a>(&'a self) -> CwdGuard<'a> {
    let path = self.0.take().else_ice("Reentrant attach");
    CwdGuard {
      base_components: path.components().count(),
      cwd: Some(path),
      _man: self,
    }
  }

  fn give(&self, b: Option<PathBuf>) {
    self.0.set(b);
  }
}

pub struct CwdGuard<'a> {
  cwd: Option<PathBuf>,
  base_components: usize,
  _man: &'a CwdManager,
}

impl<'a> CwdGuard<'a> {
  fn deref_mut(&mut self) -> &mut <Self as Deref>::Target {
    unsafe { self.cwd.as_mut().unwrap_unchecked() }
  }

  pub fn push<P: AsRef<Path>>(&mut self, path: P) {
    let p = path.as_ref();
    debug_assert!(
      !p.is_absolute(),
      "cannot push an absolute path onto CwdGuard"
    );
    self.deref_mut().push(p);
  }

  pub fn pop(&mut self) -> bool {
    let base = self.base_components;
    let buf = self.deref_mut();
    if buf.components().count() > base {
      buf.pop()
    } else {
      false
    }
  }
}

impl<'a> Debug for CwdGuard<'a> {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    self.deref().fmt(f)
  }
}

impl<'a> AsRef<PathBuf> for CwdGuard<'a> {
  fn as_ref(&self) -> &PathBuf {
    self.deref()
  }
}

impl<'a> AsRef<Path> for CwdGuard<'a> {
  fn as_ref(&self) -> &Path {
    self.deref()
  }
}

impl<'a> Deref for CwdGuard<'a> {
  type Target = PathBuf;

  fn deref(&self) -> &Self::Target {
    unsafe { self.cwd.as_ref().unwrap_unchecked() }
  }
}

impl<'a> Drop for CwdGuard<'a> {
  fn drop(&mut self) {
    if let Some(mut buf) = self.cwd.take() {
      while buf.components().count() > self.base_components {
        if !buf.pop() {
          break;
        }
      }

      self._man.give(Some(buf));
    }
  }
}

pub fn set_cwd(cwd: PathBuf) {
  CWD.set(cwd).ok().else_ice("Unable to set CWD");
}

/// Gets the current working directory
pub fn process_cwd(raw: &str) -> Option<PathBuf> {
  let path = Path::new(raw);

  if path.is_absolute() {
    return path.is_dir().then(|| path.to_path_buf());
  }

  let mut dir = current_dir().ok()?;
  for seg in raw.split(['/', '\\']).map(str::trim) {
    match seg {
      "" | "." => {}
      ".." => {
        dir.pop();
      }
      part => dir.push(part),
    }
  }

  dir.is_dir().then_some(dir)
}

#[derive(Debug, Serialize, Deserialize, Clone)]
pub struct SacToml<'a> {
  pub version: usize,

  #[serde(borrow)]
  pub project: SacProject<'a>,

  #[serde(borrow, default)]
  pub bundle: BundleProject<'a>,

  #[serde(borrow)]
  pub dependencies: HashMap<Cow<'a, str>, Dependency<'a>>,
}

#[derive(Debug, Serialize, Deserialize, Clone)]
#[serde(tag = "type")]
pub enum BundleProject<'a> {
  #[serde(rename = "lib")]
  Library {
    #[serde(borrow)]
    include: Vec<&'a str>,

    #[serde(borrow)]
    exclude: Vec<&'a str>,
  },

  #[serde(rename = "bin")]
  Binary { mode: BinaryType },
}

impl<'a> Default for BundleProject<'a> {
  fn default() -> Self {
    Self::Binary {
      mode: BinaryType::default(),
    }
  }
}

#[derive(Debug, Serialize, Deserialize, Clone)]
pub struct Dependency<'a> {
  #[serde(borrow)]
  pub name: &'a str,

  #[serde(borrow)]
  pub version: &'a str,

  #[serde(borrow)]
  pub index: &'a str,

  #[serde(borrow)]
  pub hash: &'a str,

  #[serde(borrow, default)]
  pub platforms: Vec<Platform<'a>>,
}

impl Default for SacToml<'static> {
  fn default() -> Self {
    Self {
      version: 1,
      bundle: Default::default(),
      project: Default::default(),
      dependencies: Default::default(),
    }
  }
}

#[derive(Debug, Serialize, Deserialize, Clone, Default)]
pub struct SacProject<'a> {
  #[serde(borrow)]
  pub name: Cow<'a, str>,

  #[serde(borrow)]
  pub version: &'a str,

  #[serde(borrow)]
  pub description: &'a str,

  #[serde(borrow)]
  pub authors: Vec<&'a str>,

  #[serde(borrow)]
  pub platforms: Vec<Platform<'a>>,
}

#[derive(Debug, Serialize, Deserialize, Clone, Copy, Default)]
pub enum BinaryType {
  #[default]
  #[serde(rename = "cli")]
  Cli,
  #[serde(rename = "gui")]
  Gui,
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
#[repr(transparent)]
pub struct Platform<'a>(pub Cow<'a, str>);

impl<'de: 'a, 'a> Deserialize<'de> for Platform<'a> {
  fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
  where
    D: serde::Deserializer<'de>,
  {
    let triple: Cow<'a, str> = Deserialize::deserialize(deserializer)?;

    let Ok(_) = target::check(&triple) else {
      return Err(Error::invalid_value(
        Unexpected::Str(&triple),
        &("correct target triple"),
      ));
    };

    Ok(Self(triple))
  }
}

impl<'a> Serialize for Platform<'a> {
  fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
  where
    S: serde::Serializer,
  {
    self.0.serialize(serializer)
  }
}

impl<'a> Deref for Platform<'a> {
  type Target = str;

  fn deref(&self) -> &Self::Target {
    &self.0
  }
}
