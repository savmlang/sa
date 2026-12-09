using module ./sac.psm1
using module ./icompiler.psm1

class Win32HostCompiler : IHostCompiler {
  Win32HostCompiler() {}

  [void] Compile([BuildContext]$ctx, [TargetTriple]$target) {
    throw [System.NotImplementedException]::new("Compile() not implemented.")
  }
}