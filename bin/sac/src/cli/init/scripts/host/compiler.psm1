using module ./icompiler.psm1
using module ./win32.psm1
using module ./macos.psm1
using module ./linux.psm1

function Get-HostCompiler {
  [OutputType([IHostCompiler])]
  param()

  if ($IsWindows) {
    return [Win32HostCompiler]::new()
  }

  if ($IsLinux) {
    return [LinuxHostCompiler]::new()
  }

  if ($IsMacOS) {
    return [MacOSHostCompiler]::new()
  }

  throw [System.PlatformNotSupportedException]::new("Unexpected host platform")
}