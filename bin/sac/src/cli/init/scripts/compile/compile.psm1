# compile.psm1
#
# Describes the class interface to use to compile
using module '../host/compiler.psm1'
using module '../host/icompiler.psm1'

[compiler.IHostCompiler]$compiler = Get-HostCompiler

throw [System.NotSupportedException]::new("$compiler is not implemented")