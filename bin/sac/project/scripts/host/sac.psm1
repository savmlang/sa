# DO NOT EDIT UNLESS YOU KNOW HOW TO
#
# Sac Core Utility Driver

enum Clib {
  msvc
  gnu
  musl
  darwin
}

enum Architecture {
  x64
  x86
  arm64
  armv7
  riscv64gc
  ppc64le
}

enum OperatingSystem {
  Windows
  Macos
  Linux
}

class TargetTriple {
  [OperatingSystem]$os
  [Architecture]$arch
  [Clib]$clib

  static [TargetTriple] Parse([string]$raw) {
    $parts = $raw.Trim().Split("-")
    if ($parts.Length -ne 3) {
      throw "Invalid target triple: '$raw' (expected <arch>-<os>-<clib>)"
    }

    $parsedArch = switch ($parts[0]) {
      "x86_64" { [Architecture]::x64 }
      "i686" { [Architecture]::x86 }
      "aarch64" { [Architecture]::arm64 }
      "armv7" { [Architecture]::armv7 }
      "powerpc64le" { [Architecture]::ppc64le }
      "riscv64gc" { [Architecture]::riscv64gc }
      default { throw "Unknown Architecture: $($parts[0])" }
    }

    $parsedOs = switch ($parts[1]) {
      "windows" { [OperatingSystem]::Windows }
      "linux" { [OperatingSystem]::Linux }
      "apple" { [OperatingSystem]::Macos }
      default { throw "Unknown OS: $($parts[1])" }
    }

    $parsedClib = switch ($parts[2]) {
      "msvc" { [Clib]::msvc }
      "gnu" { [Clib]::gnu }
      "musl" { [Clib]::musl }
      "darwin" { [Clib]::darwin }
      default { throw "Unknown clib: $($parts[2])" }
    }

    return [TargetTriple]@{
      os   = $parsedOs
      arch = $parsedArch
      clib = $parsedClib
    }
  }

  [string] ToSaVMTriple() {
    $archStr = switch ($this.arch) {
      ([Architecture]::x64) { "x86_64" }
      ([Architecture]::x86) { "i686" }
      ([Architecture]::arm64) { "aarch64" }
      ([Architecture]::armv7) { "armv7" }
      ([Architecture]::ppc64le) { "powerpc64le" }
      ([Architecture]::riscv64gc) { "riscv64gc" }
    }
    $osStr = switch ($this.os) {
      ([OperatingSystem]::Windows) { "windows" }
      ([OperatingSystem]::Linux) { "linux" }
      ([OperatingSystem]::Macos) { "apple" }
    }
    return "$archStr-$osStr-$($this.clib)"
  }

  [string] ToClangTriple() {
    $llvmArch = switch ($this.arch) {
      ([Architecture]::x64) { "x86_64" }
      ([Architecture]::x86) { "i686" }
      ([Architecture]::arm64) { "aarch64" }
      ([Architecture]::armv7) { "armv7" }
      ([Architecture]::ppc64le) { "powerpc64le" }
      ([Architecture]::riscv64gc) { "riscv64" }
    }

    if ($this.os -eq [OperatingSystem]::Macos) {
      return "$llvmArch-apple-darwin"
    }

    $vendorOs = switch ($this.os) {
      ([OperatingSystem]::Windows) { "pc-windows" }
      ([OperatingSystem]::Linux) { "unknown-linux" }
    }

    $abi = if ($this.arch -eq [Architecture]::armv7) {
      "$($this.clib)eabihf"
    }
    else {
      "$($this.clib)"
    }

    return "$llvmArch-$vendorOs-$abi"
  }
}

class BuildContext {
  [TargetTriple[]]$targets
  [String]$source
  
  hidden [String]$_embedDir

  hidden static [BuildContext]$_Instance = $null

  BuildContext() {
    $rawTargets = [System.Environment]::GetEnvironmentVariable("SAC_TARGETS")
    if ([string]::IsNullOrWhiteSpace($rawTargets)) {
      $this.targets = @()
    }
    else {
      $this.targets = @(
        $rawTargets.Split(",", [System.StringSplitOptions]::RemoveEmptyEntries) | ForEach-Object {
          [TargetTriple]::Parse($_)
        }
      )
    }

    $rawSource = [System.Environment]::GetEnvironmentVariable("SAC_BUILD_SOURCE")
    if ([string]::IsNullOrWhiteSpace($rawSource)) {
      throw "SAC Compilation Source was not provided by the build orchestrator."
    }

    $this.source = $rawSource

    $rawEmbed = [System.Environment]::GetEnvironmentVariable("SAC_BUILD_EMBED")
    if ([string]::IsNullOrWhiteSpace($rawEmbed)) {
      throw "SAC Compilation Embed Directory was not provided by the build orchestrator."
    }

    $this._embedDir = $rawEmbed
  }

  [String] embedDir() {
    return $this._embedDir.Replace("{TARGET}", "global")
  }
  [String] embedDir([TargetTriple]$target) {
    return $this._embedDir.Replace("{TARGET}", $target.ToSaVMTriple())
  }

  [void] info([String]$message) {
    Write-Host "sac::log=$message"
  }
  [void] log([String]$message) {
    Write-Host "sac::log=$message"
  }
  [void] build([String]$message) {
    Write-Host "sac::build=$message"
  }
  [void] warn([String]$message) {
    Write-Host "sac::warn=$message"
  }
  [void] error([String]$message) {
    Write-Host "sac::error=$message"
  }

  [void] info([TargetTriple]$target, [String]$message) {
    $this.info("[$($target.ToSaVMTriple())] $message")
  }
  [void] log([TargetTriple]$target, [String]$message) {
    $this.log("[$($target.ToSaVMTriple())] $message")
  }
  [void] build([TargetTriple]$target, [String]$message) {
    $this.build("[$($target.ToSaVMTriple())] $message")
  }
  [void] warn([TargetTriple]$target, [String]$message) {
    $this.warn("[$($target.ToSaVMTriple())] $message")
  }
  [void] error([TargetTriple]$target, [String]$message) {
    $this.error("[$($target.ToSaVMTriple())] $message")
  }

  static [BuildContext] GetInstance() {
    if ($null -eq [BuildContext]::_Instance) {
      [BuildContext]::_Instance = [BuildContext]::new()
    }
    return [BuildContext]::_Instance
  }
}

# Eagerly initialize it
[void][BuildContext]::GetInstance()