using module ./sac.psm1
using module ./icompiler.psm1

class LinuxHostCompiler : IHostCompiler {
  LinuxHostCompiler() {}

  [void] Compile([BuildContext]$ctx, [TargetTriple]$target) {
    throw [System.NotImplementedException]::new("Compile() not implemented.")
  }
}