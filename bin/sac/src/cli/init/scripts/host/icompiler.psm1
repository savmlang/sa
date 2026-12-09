using module ./sac.psm1

class IHostCompiler {
  [void] Compile([BuildContext]$ctx, [TargetTriple]$target) {
    throw [System.NotImplementedException]::new("Compile() not implemented.")
  }
}

