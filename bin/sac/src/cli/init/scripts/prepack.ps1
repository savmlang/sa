#!/usr/bin/env pwsh
#requires -Version 7.0

# Import sac utility module
using module './host/sac.psm1'

[BuildContext]$ctx = [BuildContext]::GetInstance()
$ctx.warn("Hello")