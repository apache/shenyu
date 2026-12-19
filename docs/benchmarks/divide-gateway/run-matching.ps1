# Licensed to the Apache Software Foundation (ASF) under one or more
# contributor license agreements. See the NOTICE file distributed with
# this work for additional information regarding copyright ownership.
# The ASF licenses this file to You under the Apache License, Version 2.0
# (the "License"); you may not use this file except in compliance with
# the License. You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

param(
    [int[]]$Sizes = @(100, 1000, 10000),
    [ValidateRange(1, 100)][int]$Samples = 3,
    [ValidateRange(1, 100000)][int]$Requests = 400,
    [ValidateRange(1, 100000)][int]$Rate = 100,
    [switch]$MixedConditions,
    [ValidateSet('exact', 'prefix', 'regex', 'pathPattern', IgnoreCase = $false)]
    [string]$UriMode = 'exact'
)
$ErrorActionPreference = 'Stop'
if ($Sizes | Where-Object { $_ -lt 2 -or $_ -gt 10000 }) { throw 'Each rule count must be between 2 and 10000' }
$workspace = (Resolve-Path (Join-Path $PSScriptRoot '../../..')).Path
$module = Join-Path $workspace 'shenyu-plugin/shenyu-plugin-proxy/shenyu-plugin-divide'
$java = Join-Path $env:JAVA_HOME 'bin/java.exe'
$javac = Join-Path $env:JAVA_HOME 'bin/javac.exe'
$run = Join-Path $module ('target/matching-' + (Get-Date -Format 'yyyyMMdd-HHmmss'))
$classes = Join-Path $run 'classes'
New-Item -ItemType Directory -Path $classes -Force | Out-Null
$dependencies = (Get-Content -Raw (Join-Path $module 'target/gateway-classpath.txt')).Trim()
$classpath = (Join-Path $module 'target/classes') + ';' + $dependencies
& $javac --release 17 -cp $classpath -d $classes (Join-Path $PSScriptRoot 'DivideGatewayBenchmark.java')
if ($LASTEXITCODE -ne 0) { throw 'Benchmark compilation failed' }
$fixtureClasspath = $classes + ';' + $classpath
$logback = Join-Path $run 'logback.xml'
[IO.File]::WriteAllText($logback, '<configuration><root level="OFF"/></configuration>')

function Start-Fixture([string]$Name, [string[]]$ModeArgs) {
    $arguments = @('-Xms256m', '-Xmx256m', '-XX:ActiveProcessorCount=8', "-Dlogback.configurationFile=$logback",
        "-Dbenchmark.uriMode=$UriMode", "-Dbenchmark.mixedConditions=$($MixedConditions.IsPresent)", '-cp', $fixtureClasspath, 'org.apache.shenyu.benchmark.DivideGatewayBenchmark') + $ModeArgs
    $argumentFile = Join-Path $run ($Name + '.args')
    [IO.File]::WriteAllLines($argumentFile, @($arguments | ForEach-Object { '"' + $_.Replace('\', '/').Replace('"', '\"') + '"' }))
    $options = @{
        FilePath = $java
        ArgumentList = ('"@' + $argumentFile + '"')
        WindowStyle = 'Hidden'
        PassThru = $true
        RedirectStandardOutput = Join-Path $run ($Name + '.out.log')
        RedirectStandardError = Join-Path $run ($Name + '.err.log')
    }
    return Start-Process @options
}

function Read-Ready([string]$Path, [Diagnostics.Process]$Process) {
    $deadline = [DateTime]::UtcNow.AddSeconds(90)
    while (!(Test-Path -LiteralPath $Path) -or (Get-Item -LiteralPath $Path).Length -eq 0) {
        if ($Process.HasExited -or [DateTime]::UtcNow -gt $deadline) { throw "No ready file $Path. Check $run" }
        Start-Sleep -Milliseconds 100
    }
    return (Get-Content -Raw -LiteralPath $Path).Trim()
}

function Measure-Fixture([string]$Name, [int]$Port, [int]$Rules) {
    $resultPath = Join-Path $run ($Name + '.json')
    $load = Start-Fixture "load-$Name" @('matching-load', "$Port", "$Requests", "$Rate", $resultPath, "$Rules")
    $timeoutMillis = [int]([Math]::Ceiling($Requests * 1000.0 / $Rate) + 120000)
    try {
        if (!$load.WaitForExit($timeoutMillis) -or $load.ExitCode -ne 0) { throw "Load failed; inspect $run for $Name" }
    } finally {
        if (!$load.HasExited) { Stop-Process -Id $load.Id }
    }
    $data = Get-Content -Raw -LiteralPath $resultPath | ConvertFrom-Json
    if ($data.successes -ne $Requests -or $data.errors -ne 0) { throw "$Name contains failed or wrongly routed requests" }
    [pscustomobject]@{
        scenario = $Name
        mixed_conditions = $MixedConditions.IsPresent
        uri_mode = $UriMode
        rules = $Rules
        requests = $data.requests
        errors = $data.errors
        successful_rps = [Math]::Round($data.successes * 1e9 / $data.elapsed_ns, 2)
        p99_ms = [Math]::Round($data.p99_ns / 1e6, 3)
        scheduled_p99_ms = [Math]::Round($data.scheduled_p99_ns / 1e6, 3)
        gateway_cpu_ms = if ($null -ne $data.cpu_ns) { [Math]::Round($data.cpu_ns / 1e6, 2) }
        gateway_allocated_bytes_per_request = if ($null -ne $data.allocated_bytes) {
            [Math]::Round($data.allocated_bytes / $data.successes, 1)
        }
    }
}

$environment = @(
    "JDK: $(& $java -version 2>&1 | Select-Object -First 1)",
    "OS: $([System.Environment]::OSVersion.VersionString)",
    "Host logical processors: $([System.Environment]::ProcessorCount)",
    'JVM: -Xms256m -Xmx256m -XX:ActiveProcessorCount=8',
    "Rule URI mode: $UriMode",
    "Mixed header and query conditions: $($MixedConditions.IsPresent)",
    "Configured rules: $($Sizes -join ', '); rate: $Rate; requests per sample: $Requests; samples: $Samples",
    'Generator, gateway and one upstream are separate processes on the same loopback host; upstream delay 2 ms.'
)
[IO.File]::WriteAllLines((Join-Path $run 'environment.txt'), $environment)
Write-Output "Matching output: $run"
$upstreamPath = Join-Path $run 'upstreams.json'
$upstream = Start-Fixture 'upstream' @('upstream', $upstreamPath, '1')
try {
    $upstreamPort = [int[]](Read-Ready $upstreamPath $upstream | ConvertFrom-Json)
    $rows = @(
        for ($sample = 1; $sample -le $Samples; $sample++) {
            Measure-Fixture "direct-$sample" $upstreamPort[0] 0
        }
        foreach ($size in $Sizes) {
            for ($sample = 1; $sample -le $Samples; $sample++) {
                $variants = if ($sample % 2 -eq 1) { @('off', 'on') } else { @('on', 'off') }
                foreach ($cache in $variants) {
                    $name = "$size-cache-$cache-$sample"
                    $portFile = Join-Path $run "$name.port"
                    $enabled = ($cache -eq 'on').ToString().ToLowerInvariant()
                    $gateway = Start-Fixture $name @('matching-gateway', $upstreamPath, $portFile, "$size", $enabled)
                    try {
                        Measure-Fixture $name ([int](Read-Ready $portFile $gateway)) $size
                    } finally {
                        if (!$gateway.HasExited) { Stop-Process -Id $gateway.Id }
                    }
                }
            }
        }
    )
    $rows | Export-Csv -NoTypeInformation -Encoding UTF8 -Path (Join-Path $run 'summary.csv')
    $rows
} finally {
    if (!$upstream.HasExited) { Stop-Process -Id $upstream.Id }
}
