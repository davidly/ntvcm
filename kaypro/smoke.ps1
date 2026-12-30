# Run in isolation. The emulator and font must be inside the SDL executable.
$ErrorActionPreference = 'Stop'
$dir = [IO.Directory]::CreateDirectory([IO.Path]::Combine([IO.Path]::GetTempPath(), 'kaypro test ' + [guid]::NewGuid()))
try {
    & "$PSScriptRoot\m.bat" --smoke $dir.FullName
    if ($LASTEXITCODE) { throw 'Kaypro test build failed' }
    Push-Location $dir.FullName
    try {
        # Scroll, then home the cursor as Turbo Pascal does on entering its editor.
        $message = ("stale`r`n" * 24) + [char]27 + '[HSTATUS$'
        $fixture = [byte[]](@(0x11,9,1, 0x0e,9, 0xcd,5,0, 0xc9) + [Text.Encoding]::ASCII.GetBytes($message))
        [IO.File]::WriteAllBytes("$dir\test.com",$fixture)
        $rows = @(& .\kaypro.exe -C -d -p test.com)
        if ($LASTEXITCODE -ne 0 -or $rows[0] -notlike 'STATUS*') {
            throw "Expected STATUS on the first CRT row, got '$($rows[0])'"
        }
        # Check argument A, read a and Shift+K, return K through BDOS 108.
        [byte[]]$program = @(
            0x3a,0x82,0, 0xfe,65, 0x1e,1, 0xc2,25,1,
            0x0e,1, 0xcd,5,0, 0xfe,97, 0xc2,25,1, 0x0e,1, 0xcd,5,0, 0x5f,
            0x16,0, 0x0e,108, 0xcd,5,0, 0xc9
        )
        [IO.File]::WriteAllBytes("$dir\test.com",$program)
        & .\kaypro.exe -C test.com ABC
        if ($LASTEXITCODE -ne 75) { throw "Expected guest exit 75, got $LASTEXITCODE" }
        'Kaypro SDL smoke test passed.'
    } finally {
        Pop-Location
    }
} finally {
    $dir.Delete($true)
}
