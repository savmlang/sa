use std::{
  borrow::Cow,
  collections::HashMap,
  env::current_dir,
  ops::Deref,
  path::{Path, PathBuf},
  sync::OnceLock,
};

use serde::{
  Deserialize, Serialize,
  de::{Error, Unexpected},
};

use crate::cli::target;

pub mod error;

pub static CWD: OnceLock<PathBuf> = OnceLock::new();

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

    #[serde(borrow)]
    prepack: Option<&'a str>,
  },

  #[serde(rename = "bin")]
  Binary {
    #[serde(borrow)]
    build: Option<&'a str>,

    mode: BinaryType,
  },
}

impl<'a> Default for BundleProject<'a> {
  fn default() -> Self {
    Self::Binary {
      build: None,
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
