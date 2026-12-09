using module ./sac.psm1
using module ./icompiler.psm1

class MacOSHostCompiler : IHostCompiler {
  MacOSHostCompiler() {}

  [void] Compile([BuildContext]$ctx, [TargetTriple]$target) {
    throw [System.NotImplementedException]::new("Compile() not implemented.")
  }
}