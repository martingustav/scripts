# restart-emacs-daemon.ps1
$bin    = "C:\Program Files\Emacs\emacs-31.1\bin"
$client = Join-Path $bin "emacsclient.exe"

# Ask the running daemon for its PID; this fails if no daemon is running.
$daemonPid = & $client -e "(emacs-pid)" 2>$null

if ($LASTEXITCODE -eq 0 -and $daemonPid) {
    # Clean shutdown: runs kill-emacs-hook, so recentf/savehist/places get saved.
    & $client -e "(progn (save-some-buffers t) (kill-emacs))" 2>$null | Out-Null
    # Give it up to 15 s to exit; only force-kill if it hangs.
    Wait-Process -Id $daemonPid -Timeout 15 -ErrorAction SilentlyContinue
    Stop-Process -Id $daemonPid -Force -ErrorAction SilentlyContinue
}

& (Join-Path $bin "runemacs.exe") --daemon
