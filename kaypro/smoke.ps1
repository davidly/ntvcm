# Check the CP/M command tail, keyboard, exit status and window lifetime.
$ErrorActionPreference = 'Stop'
Add-Type @"
using System;
using System.Runtime.InteropServices;
public class KayproTest {
    [DllImport("user32.dll", CharSet=CharSet.Unicode)]
    public static extern IntPtr FindWindow(string cls, string name);
    [DllImport("user32.dll")]
    public static extern IntPtr SendMessage(IntPtr hwnd, int msg, int key, int flags);
    [DllImport("user32.dll")]
    public static extern int GetWindowLong(IntPtr hwnd, int index);
    [DllImport("user32.dll")]
    public static extern bool GetWindowRect(IntPtr hwnd, [Out] int[] rect);
    [DllImport("user32.dll")]
    public static extern IntPtr MonitorFromWindow(IntPtr hwnd, int flags);
    [DllImport("user32.dll", CharSet=CharSet.Unicode)]
    public static extern bool GetMonitorInfo(IntPtr monitor, [In,Out] int[] info);
    [DllImport("user32.dll")]
    public static extern bool PostMessage(IntPtr hwnd, int msg, int key, int flags);
}
"@
function Get-CrtWindow { [KayproTest]::FindWindow('KayproCRT', 'Kaypro II') }
if ((Get-CrtWindow) -ne [IntPtr]::Zero) { throw 'Close existing Kaypro windows before this test.' }
$dir = [IO.Directory]::CreateDirectory([IO.Path]::Combine([IO.Path]::GetTempPath(), 'kaypro test ' + [guid]::NewGuid()))
try {
    # Scroll, then home the cursor as Turbo Pascal does on entering its editor.
    # A 23-row viewport inside the 24-row buffer leaves a stale first line.
    $message = ("stale`r`n" * 24) + [char]27 + '[HSTATUS$'
    $fixture = [byte[]](@(0x11,9,1, 0x0e,9, 0xcd,5,0, 0xc9) + [Text.Encoding]::ASCII.GetBytes($message))
    [IO.File]::WriteAllBytes((Join-Path $dir.FullName 'test.com'),$fixture)
    Push-Location $dir.FullName
    try {
        $rows = @(& (Join-Path $PSScriptRoot 'kaypro.exe') -C -d -p test.com)
        if ($LASTEXITCODE -ne 0 -or $rows[0] -notlike 'STATUS*') {
            throw "Expected STATUS on the first CRT row, got '$($rows[0])'"
        }
    } finally {
        Pop-Location
    }
    # Print the first letter of the argument, read K and return its ASCII
    # value via BDOS 108. Return 1 if the argument was lost.
    [byte[]]$program = @(
        0x3a,0x82,0, 0xfe,65, 0x1e,1, 0xc2,22,1,
        0x5f, 0x0e,2, 0xcd,5,0, 0x0e,1, 0xcd,5,0, 0x5f,
        0x16,0, 0x0e,108, 0xcd,5,0, 0xc9
    )
    [IO.File]::WriteAllBytes((Join-Path $dir.FullName 'test.com'),$program)
    $p = Start-Process -WindowStyle Hidden -PassThru -WorkingDirectory $dir.FullName -FilePath (Join-Path $PSScriptRoot 'kaypro.exe') -ArgumentList '-C test.com ABC'
    for ($i=0; $i -lt 100 -and !$p.HasExited; $i++) {
        Start-Sleep -Milliseconds 50
        $window = Get-CrtWindow
        if ($window -ne [IntPtr]::Zero) { break }
    }
    if (!$window -or $p.HasExited) { throw "No CRT, exit code $($p.ExitCode)" }
    Start-Sleep -Milliseconds 300
    $before = [int[]]::new(4)
    $after = [int[]]::new(4)
    $monitor = [int[]]::new(10)
    $monitor[0] = 40
    $id = [KayproTest]::MonitorFromWindow($window,2)
    if (![KayproTest]::GetMonitorInfo($id,$monitor) -or ![KayproTest]::GetWindowRect($window,$before)) {
        throw 'Cannot query monitor or CRT bounds'
    }
    # F11 down, auto-repeat and release must toggle once without reaching CP/M.
    [void][KayproTest]::SendMessage($window,0x100,122,0x570001)
    [void][KayproTest]::SendMessage($window,0x100,122,0x40570001)
    [void][KayproTest]::SendMessage($window,0x101,122,0xC0570001)
    if (([KayproTest]::GetWindowLong($window,-16) -band 0xCF0000) -or
        ![KayproTest]::GetWindowRect($window,$after) -or "$after" -ne "$($monitor[1..4])") {
        throw "Expected borderless monitor bounds $($monitor[1..4]), got $after"
    }
    [void][KayproTest]::SendMessage($window,0x100,122,0x570001)
    [void][KayproTest]::SendMessage($window,0x101,122,0xC0570001)
    if (!([KayproTest]::GetWindowLong($window,-16) -band 0xCF0000) -or
        ![KayproTest]::GetWindowRect($window,$after) -or "$after" -ne "$before") {
        throw "Expected restored window bounds $before, got $after"
    }
    if (![KayproTest]::PostMessage($window,0x102,75,0x250001)) { throw 'Sending K failed' }
    if (!$p.WaitForExit(5000) -or $p.ExitCode -ne 75 -or (Get-CrtWindow) -ne [IntPtr]::Zero) {
        throw "Expected window closure and exit code 75, got $($p.ExitCode)"
    }
    'Kaypro smoke test passed.'
} finally {
    if ($window -and $p -and !$p.HasExited) {
        [void][KayproTest]::PostMessage($window,0x10,0,0)
        [void]$p.WaitForExit(2000)
    }
    [IO.File]::Delete((Join-Path $dir.FullName 'test.com'))
    $dir.Delete()
}
