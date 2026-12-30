$ErrorActionPreference = 'Stop'
$rom = Join-Path $PSScriptRoot '81-146a.bin'
if (![IO.File]::Exists($rom)) {
    [Net.ServicePointManager]::SecurityProtocol = [Net.SecurityProtocolType]::Tls12
    (New-Object Net.WebClient).DownloadFile('https://raw.githubusercontent.com/ivanizag/kaypro-disassembly/master/chars/81-146a.bin', $rom)
}
$hash = [Security.Cryptography.SHA256]::Create().ComputeHash([IO.File]::ReadAllBytes($rom))
if ([BitConverter]::ToString($hash).Replace('-', '') -ne 'CDE431C9E506EDF11261F7E7D52FD60B1A43FE2D9EA0D3E06F271D4CAB4884FA') {
    throw "Unexpected character ROM. Check $rom and retry."
}
$bytes = [IO.File]::ReadAllBytes($rom)
$lines = @('static constexpr unsigned char font[] = {')
for ($i=0; $i -lt $bytes.Length; $i+=16) {
    $lines += ($bytes[$i..($i+15)] -join ',') + ','
}
$lines += '};'
[IO.File]::WriteAllLines((Join-Path $PSScriptRoot 'font.inc'),$lines,[Text.Encoding]::ASCII)
