// <arch> - <os> - <abi>

use std::borrow::Cow;

use crate::manifest::Platform;

type TriplePart = &'static [u8];

const TRIPLE_CHECKER: &[
  // (os, [(Arch, Abi)])
  (TriplePart, &[(TriplePart, TriplePart)])
] = &[
  (
    b"windows",
    &[
      (b"x86_64", b"msvc"),
      (b"i686", b"msvc"),
      (b"aarch64", b"msvc")
    ]
  ),
  (
    b"apple",
    &[
      (b"aarch64", b"darwin")
    ]
  ),
  (
    b"linux",
    &[
      (b"x86_64", b"gnu"),
      (b"x86_64", b"musl"),

      (b"i686", b"gnu"),
      (b"i686", b"musl"),

      (b"aarch64", b"gnu"),
      (b"aarch64", b"musl"),

      (b"powerpc64le", b"gnu"),
      (b"powerpc64le", b"musl"),

      (b"riscv64gc", b"gnu"),
      (b"riscv64gc", b"musl"),

      (b"armv7", b"gnueabihf"),
      (b"armv7", b"musleabihf"),
    ]
  )
];

#[inline(always)]
pub fn check(target: &str) -> Result<Platform<'static>, String> {
  let mut triple = target.split("-");

  let arch = triple.next().ok_or_else(|| format!("arch not found"))?;
  let os = triple.next().ok_or_else(|| format!("os not found"))?;
  let cabi = triple.next().ok_or_else(|| format!("env not found"))?;

  let None = triple.next() else {
    return Err(format!("Invalid Target Triple"));
  };

  let ostuples = TRIPLE_CHECKER
    .iter()
    .find(|&triple| triple.0.eq(os.as_bytes()))
    .ok_or_else(|| format!("OS not found"))?
    .1;

  ostuples
    .iter()
    .find(|(architecture, env)| (*architecture).eq(arch.as_bytes()) && (*env).eq(cabi.as_bytes()))
    .ok_or_else(|| format!("Invalid architecture, cabi pair for the OS"))?;

  Ok(Platform(Cow::Owned(target.into())))
}
