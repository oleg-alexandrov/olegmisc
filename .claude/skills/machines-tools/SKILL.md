---
name: machines-tools
description: Machine map and local tooling - the l1/Mac mini (mac_arm)/NASA work Mac (nasa_mac)/pfe/Athena boxes with their build commands, ssh aliases and quirks, the common stereo_gui aliases (sg/sw/swa/sgm), and how to send email to Oleg via msmtp. Load when choosing a machine to run work on, using a viewing alias, or emailing Oleg.
---

## Machines

- **lunokhod1** (`l1`) - primary dev/build/git box (g++ 12.4 in `asp_deps`, 16
  cores). Build: `make -C ~/projects/StereoPipeline/build -j16` then `make -C
  ~/projects/StereoPipeline/build install` (always install). Same layout as the
  Macs, recipe and per-box table in [[asp-dev-build]]. Remotes: `origin`=fork,
  `god`=org. Disk usage, storage, cleanup on l1: [[l1-storage]].
  **l1 is the COMPLETE data copy** (isis3data ~1 TB incl. full lro/mro/tgo, isis_test_data,
  StereoPipelineTest/data). Anything another box has that l1 lacks gets pushed to l1 too,
  unless it is huge (Oleg 2026-12-11). The Macs carry subsets: neon pulls from l1 (fast over
  the VPN, ~13 MB/s), and big missions as mac_arm's trimmed copies.
- **Mac mini** (`ssh mac_arm`) - notes/docs machine + secondary build. The alias
  is defined in `~/.ssh/config` as `HostName localhost`, `Port 3079`,
  `ProxyJump pfx`, and works non-interactively - just use `ssh mac_arm '<cmd>'`
  directly; do NOT grep `~/.ssh/config` to rediscover it. Port 3079 on pfx is a REVERSE
  tunnel that mac_arm opens, so the route is the same from neon and l1. `channel 0: open
  failed: connect failed: Connection refused` means that tunnel is down (mac_arm asleep,
  off, or its tunnel process died). Only mac_arm can reopen it; ask Oleg.
  mac_arm is NEVER on the NASA VPN and CANNOT reach l1 (l1 is inside the NASA network).
  SECOND ROUTE since 2026-12-11: `ssh mac_arm_direct` = home router UPnP forward
  71.198.63.254:40022 -> mac_arm:22, kept alive by an hourly launchd agent on mac_arm, with
  mac_arm's sshd locked to keys and NASA/LAN/localhost sources. Works from neon over the
  VPN. On the desk, neon and mac_arm cannot see each other while the Cisco VPN is up.
  **VPN DROP on neon (l1/pfx unreachable): use mac_arm as the backdoor hub:** `ssh
  mac_arm_lan` (home LAN, works only with the VPN down), then from there `ssh pfx` or
  `ssh l1`, no passcode needed. Detail,
  troubleshooting, and the launchd multicast trap: [[mac-arm-access]]. The pfe route ends
  at pfe's localhost:3079. A VPN drop on neon does not touch
  mac_arm. Its tunnel survives as long as pfe (the PFX_HOST it lands on, pfe25 as of
  2026-12-11) keeps it. Going via l1 (`ssh l1 'ssh mac_arm ...'`) uses the SAME pfe hop, so
  it helps only when neon's own path to pfe is down (VPN drop). To tell a dead tunnel from a
  bad hop, check on pfe `ss -ltn | grep :3079`. The jump host
  must be the SAME pfe node as the tunnel's PFX_HOST, or 3079 is not there. mac_arm does
  not sleep (displaysleep 0 holds a powerd assertion), so a drop is network-side.
  Restarting needs a SecurID passcode (`bash ~/bin/tunnel.sh` on mac_arm, by Oleg), so it
  cannot be auto-restarted. Since 2026-12-11 a launchd agent on mac_arm
  (`~/Library/LaunchAgents/com.oalexan1.tunnelwatch.plist`, runs `~/bin/tunnel_watch.sh`
  every 10 min) checks end to end through the tunnel's own 3102 forward (no passcode) that
  pfe answers and 3079 listens, and emails Oleg once after two failed checks. It never
  touches the tunnel. Log `~/.ssh/tunnel_watch.log`. Drop dated 2026-12-11 (cause unknown,
  uptime 9 days, no sleep). **NEVER run heavy compute
  on the Mac mini** (repeatedly burned): it is a notes/light + build box, NOT a
  compute node. It OOMs under real compute and the whole session wedges - nothing
  finishes. Any script that invokes `parallel_stereo`/`stereo`/`bundle_adjust`
  (or correlation) in any non-trivial way must NOT run here - send it to pfe (qsub)
  or l1. Compiling and light C++ testing here is fine; running real stereo is not. It mirrors Oleg's repos
  at the same paths as l1 (`~/projects/StereoPipeline`, `~/projects/StereoPipelineTest`,
  etc.; ASP remotes `god`=org, `origin`=fork), so it is the place to check what a
  Mac-side bot committed/pushed. It has a
  FULL working ASP/VW C++ dev build: `make -C ~/projects/StereoPipeline/build
  install` (VW: `~/projects/visionworkbench/build`), against `asp_deps`;
  `~/projects/StereoPipeline/install/bin` holds the C++ tools you actually run
  (`stereo`, `point2dem`, `stereo_tri`, ...). **YOU CAN compile and test C++ right
  here - never assume C++ needs l1**; l1 is for regolding/heavy runs, not for being
  the only place that builds. **Always `make install`** (never bare `make`;
  installed libs go stale). Storage is
  tight - wipe stale `/tmp` cruft (never active/this-session work; if unsure ask).
  **No `timeout`/`gtimeout` on this Mac** - never wrap commands in `timeout` (it
  exits 127 "command not found", which silently looks like the wrapped command
  failed - cost a whole night of false "pfe down"). To bound an `ssh` probe use
  `ssh -o ConnectTimeout=N`. Detail: `~/projects/pleiades_notes.sh`.
  **This bites AGAIN with REMOTE commands: `ssh mac_arm 'timeout N <cmd>'` runs
  `timeout` ON THE MAC (none there) - it errors "command not found" and `<cmd>`
  never runs, which looks like `<cmd>` failed (falsely concluded a mac `git pull`
  couldn't reach github, 2026-08-10). Put any `timeout` on the l1 SIDE, wrapping
  the whole `ssh` (`timeout N ssh mac_arm '<cmd>'`), never inside the remote
  command. Same for any Mac-run script.**

- **NASA work MacBook Pro** (`ssh nasa_mac`, hostname `neon`, Apple M5, 24 GB, macOS
  26, set up 2026-11-18). On the NASA VPN, so it reaches l1
  DIRECTLY. `bash ~/bin/tunnel.sh` on neon opens only the free reverse tunnel l1:5009 ->
  neon:22 and points Host pfx at `localhost:6078` + `ProxyJump l1` (`set_pfx_target.py
  l1 6078`), reusing l1's own multi-day pfx tunnel: no SecurID, and a VPN drop costs
  only the l1 leg (since 2026-12-10, the old neon:6079 sfe tunnel was removed). Never kill l1's
  pfx tunnel from neon.
  l1 alias: `HostName localhost`, `Port 5009`. mac_arm alias: same plus `ProxyJump
  l1` and `HostKeyAlias nasa_mac` (neon offers its ECDSA host key on that route).
  neon's own `~/.ssh/config` has `l1` (direct), `pfx` (localhost:6078, ProxyJump l1),
  `mac_arm` (`ProxyJump pfx`), and the `sfe` + `*.nas.nasa.gov` blocks. Jamf's `/etc/ssh/ssh_config.d/0-asani-gssapi.conf`
  sets a global `PKCS11Provider` (PIV badge), which makes an interactive ssh ask for the
  badge PIN. Each of the three blocks therefore carries `PKCS11Provider none`,
  `IdentityFile ~/.ssh/id_rsa`, `IdentitiesOnly yes` (2026-11-18). neon's key is in l1, pfx and mac_arm
  `authorized_keys`, and mac_arm's key is in neon's. The tunnel dies on reboot,
  sleep, VPN drop or network change, so a refused connection means "ask Oleg to
  rerun tunnel.sh on neon", not a dead Mac. **A Cisco VPN drop ALWAYS takes neon's
  tunnels down, and that is as good as it gets:** nothing on neon survives it. l1's own
  pfx tunnel is unaffected, which is why neon reaches pfx through l1 by default.
  Seen 2026-12-10: VPN dropped ~24 h after connecting, all ssh died with `client_loop:
  send disconnect: Broken pipe` (client side, i.e. local path gone, not a server kill),
  and `/opt/cisco/secureclient/bin/vpn state` said Disconnected. Display-off alone does
  NOT kill it (survived 10 h overnight, sleep is off). Fix: reconnect VPN, rerun
  tunnel.sh (no passcode in the default via-l1 mode). To diagnose a drop, read `~/.ssh/tunnel_neon.log` and
  `~/.ssh/tunnel_neon_proxy.log` (tunnel.sh writes a dated header per start, log mtime =
  drop time, `Transferred ... in N seconds` = uptime), then `vpn state` and
  `pmset -g log | grep Notification`. The unified log shows nothing for Cisco, the
  disconnect reason is in the Cisco GUI under Statistics / Message History. After the
  VPN came back, macOS kept a cached failed lookup for lunokhod1 (`host` resolved it,
  ssh/nc did not, flushing needs sudo). So neon's `Host l1 lunokhod1
  lunokhod1.ndc.nasa.gov` block uses `HostName 143.232.65.116` + `HostKeyAlias
  lunokhod1.ndc.nasa.gov` (2026-12-10). This also covers tunnel.sh, which calls ssh with
  the full name. If l1 ever changes IP, update that line. Jamf-managed (jamf.arc.nasa.gov) and Oleg is NOT admin: installs into
  `/Applications` and any "PIN" (PIV badge) admin prompt fail. **NEVER run a debugger on
  neon (lldb, gdb, dtruss):** attaching pops a "Developer Tools Access" PIN dialog that
  Oleg cannot grant and that blocks his screen. Debug crashes on mac_arm or l1 instead
  (2026-12-10, an lldb backtrace of a crashing spiceinit). Burned AGAIN 2026-12-11 (lldb on a
  cam_gen segfault: the rule was here, the skill was not loaded), so it is now ENFORCED by the
  hook `~/.claude/hooks/debugger-guard.sh` (denies lldb/gdb/debugserver/dtrace/dtruss as a
  command, on neon only). To locate a crash on neon: temporary prints, or
  `DYLD_PRINT_LIBRARIES=1` first. A dev binary whose rpath lists another install's `lib`
  loads THAT libAsp* (the 12-11 cause). In-process tools need no
  PIN and work on neon: a small `DYLD_INSERT_LIBRARIES` dylib whose SIGTRAP/SIGSEGV
  handler prints `backtrace_symbols_fd`, plus Guard Malloc
  (`/usr/lib/libgmalloc.dylib`). neon is an M5 with hardware memory tagging, so it
  traps on heap corruption that other Macs silently survive. A random rc 133 there
  means a real memory bug, see [[asp-deps-tarball]] (ale asp_8). Use Self Service, or
  put apps in `~/Applications` and clear quarantine (`xattr -dr com.apple.quarantine
  <app>`) so they do not run translocated. **VS Code on neon: use the user copy
  `~/Applications/Visual Studio Code.app`.** The Jamf one in `/Applications` is broken
  (576 root-only 0600 node-compile-cache files, Self Service "reinstall" is skipped as an
  older version, fix needs IT). The neon block of `~/.zshrc` puts the user copy's `bin`
  first on PATH, so `code <file>` opens the good one. From a shell that predates that
  (or a Claude session), use `open -a "$HOME/Applications/Visual Studio Code.app" <file>`.
  GUI scripting over ssh fails ("osascript
  is not allowed assistive access"), and `pbcopy` over ssh does not reach the GUI
  clipboard. `~` is an olegmisc checkout and `~/projects` a projects clone, same
  layout as mac_arm. Conda is Miniforge (conda-forge only) in `~/miniconda3`,
  loaded by `.zshrc` with no env activated, and `gh` is `~/miniconda3/envs/gh/bin/gh`
  (logged in as oleg-alexandrov via the keyring, 2026-12-01). The first `curl` on PATH
  is `asp_deps/bin/curl`, which fails with exit 77 on a stale CA path (a deps-tarball
  defect, see [[build-env]]), so use `/usr/bin/curl` for web fetches.
  Homebrew (no admin) is a git clone in `~/homebrew` (put on PATH by `.zshrc` before
  conda), and cmake comes from it. `~/homebrew` MUST keep its own `.git`: without one,
  `brew update` runs git against the enclosing olegmisc repo.
  iTerm2 (in `~/Applications`) once injected `it2 handle-agent-hook` hooks into the
  shared `~/.claude/settings.json` (dropped 2026-12-01, breaks other boxes). If they
  reappear, `git checkout` the file and decline iTerm2's Claude Code integration.
  Claude Code is the native install at `~/.local/bin/claude`. GitHub ssh uses `~/.ssh/id_rsa` (`oalexan1@neon`). Light
  work only, same rule as the Mac mini. ASP dev build (2026-11-18): `asp_deps` in
  `~/miniconda3/envs` from the published deps tarball, VW + ASP built into
  `~/projects/StereoPipeline/install`, like on mac_arm. Recipe: [[asp-dev-build]].
  Keyboard (no Karabiner, no Accessibility grants under Jamf, so AeroSpace cannot
  run): do NOT swap Option/Cmd in System Settings > Modifier Keys. That swap made Alt
  send Cmd and broke iTerm's Option+Left/Right tab switching (2026-11-18). Instead
  each behavior is per-app or a macOS shortcut: iTerm Option+arrows = prev/next tab,
  Chrome App Shortcuts (NSUserKeyEquivalents) give Ctrl+C/V/X/T/W..., and macOS
  hotkey 30 (area screenshot) is Option+Shift+4. Native Spaces use Ctrl+arrows and
  Ctrl+1..4.

- **Reach pfe with `ssh pfx`, NOT `ssh pfe`.** `pfx` is the ssh-config alias that
  hops through the sfe secure front end onto a pfe node (lands on e.g. pfe21) and
  works non-interactively (no SecurID prompt). `ssh pfe` goes through a different
  ProxyCommand that demands a 2FA passcode and fails non-interactively. So for ALL
  pfe access (probes, scp, running commands) use `ssh pfx` / `scp ... pfx:`. lfe is
  `ssh pfx` then `ssh lfe`.

- **Reachability check first (auto mode):** when a task depends on `l1` or
  `pfe`, probe them BEFORE committing to a plan (`ssh pfx` with `-o ConnectTimeout=8`).
  A dead host found mid-pipeline stalls an autonomous run. Cheap to test up front.

- **Athena / Turin** (another supercomputer, separate from Pleiades) - reach via
  **`ssh athfe01`** (..04); the hostname `athena` does NOT resolve. Model
  **`tur_ath`** (Turin, 256c), OWN scheduler, submit from athfe ONLY with
  **`/opt/pbs/bin/qsub`** (not `/PBS/bin/qsub`). `node_stats.sh` does NOT show the
  per-model Free table there - gauge load with `qstat`. **FULLY VISIBLE
  (confirmed 2026-08-07): `/nobackup`, `~/projects`, AND the ASP dev build
  (`~/projects/BinaryBuilder/StereoPipeline/bin`) are ALL visible from Athena
  compute nodes, so Athena runs ASP jobs EXACTLY like any pfe node - no data
  staging needed. It just has MORE cores per node (256 vs 28/40) and is MORE
  EXPENSIVE (higher SBU). Use it like any other node when you need throughput.**
  Single-node Athena: NO `--nodes-list` (ssh distribution to the HSN hostname is
  flaky and killed a job) - use `--processes`/`--threads-multiprocess` for local
  parallelism instead. Flaky historically; default to `bro_ele` for small work,
  reach for tur_ath when a big core count helps. Full detail + submit sample:
  `~/projects/pleiades_notes.sh` (athfe entry, "HOW TO FIND ATHENA").

Per-machine build commands, conda init, paths, the athfe tunnel hop, `/tmp`
triage: `~/projects/machines.sh` (and `install_asp_notes.sh`).

## Common Aliases

Full list in `~/.bash_aliases`. Viewing aliases/functions (`sg`, `sw`, `swa`, `sgm`) -
see the defs in `~/projects/aliases_notes.sh`. Quick:
- `sg` = `stereo_gui --window-size 1500 1000 --font-size 12` (view images/DEMs)
- `swa` = `sg -w --hide-all` (single-window overlay, start hidden)
- `sgm <min> <max> <files>` = stereo_gui colorbar view clamped to that range (geodiffs/DEMs)
- To point Oleg at a spot, give `stereo_gui --zoom-proj-win xmin ymin xmax ymax <files>`
  (projected coords, georeferenced images). It zooms on startup and implies
  `--zoom-all-to-same-region`. About 500 m wide is a good review zoom. Hand him the full
  command with this flag, not a bare `-projwin` (that is a GDAL flag, not a gui one).
- VS Code on mac_arm: the RUNNING app is the per-user one, not /Applications. Open a file
  in a new window with
  `"$HOME/Applications/Visual Studio Code.app/Contents/Resources/app/bin/code" --new-window <file>`.
  `code` is not on PATH.

## Sending Email to Oleg

Recipient is always `oleg.alexandrov@gmail.com`. Transport is `msmtp` (same
mailer the nightly uses). Compose an RFC822 file (Subject header first, blank
line, then body - put full https URLs inline, Oleg copy-pastes them), then pipe
it in. Do NOT inline a multi-line body in a remote ssh string (nested quoting
eats newlines).
```bash
cat > /tmp/claude_mail.txt <<'MSG'
Subject: <one-line subject>
To: oleg.alexandrov@gmail.com

<body>
MSG
msmtp oleg.alexandrov@gmail.com < /tmp/claude_mail.txt   # Mac local msmtp (primary)
```
Mac msmtp = `/opt/homebrew/bin/msmtp`, config `~/.msmtprc` (perms 600). Fallback
if the Mac config breaks - l1's msmtp over ssh, piping the same file as stdin:
`ssh l1 '~/miniconda3/envs/gh/bin/msmtp oleg.alexandrov@gmail.com' < /tmp/claude_mail.txt`.
Exit 0 = accepted. Full detail: `~/projects/send_email_notes.sh`.

## ssh login banners (l1, pfe, athena) - the banner is on STDERR

These U.S. Government hosts print a long CUI banner on every login. The banner is
sent by the ssh CLIENT to its **local stderr** (an sshd pre-auth `Banner`; a remote
`~/.hushlogin` does NOT suppress it - that only hushes /etc/motd). The real command
output is on **stdout**. So the clean, principled fix is to drop the ssh client's
stderr - do NOT rely on fragile content-based grep filters:

- **Default:** `ssh pfe "cmd 2>&1" 2>/dev/null` - the INNER `2>&1` runs on the remote
  and folds the remote command's own stderr (tracebacks, warnings) INTO stdout, so
  you still SEE real remote errors; the OUTER `2>/dev/null` drops only the ssh-client
  banner. Clean stdout, real errors kept, no banner.
- **Stdout-only:** `ssh pfe "cmd" 2>/dev/null` - clean, but drops the remote command's
  real stderr too (fine when you only need stdout and detect failure by missing output).
- Verified 2026-08-27: split test proved 0 banner lines on stdout, all on stderr, for
  both forms. This beats the old `grep -vE 'information system|...'` hack, which is
  content-fragile and occasionally still leaks.

Batch all remote ops into ONE ssh call - MOTD/banner overhead is ~10s per call.
(Reaching pfe: use `ssh pfx`, NOT `ssh pfe`. Confirmed 2026-09-04: `ssh pfe` hits
the sfe bastion which rejects publickey and demands a SecurID passcode -
`Permission denied (publickey,keyboard-interactive)` - so it CANNOT run headless.
`pfx` keys straight through to a pfe node. mac_arm keys in headless via the
passwordless `~/.ssh/id_rsa` and needs no passcode.)

## NEVER add `-o BatchMode=yes` to these ssh probes (CRITICAL)

`mac_arm` and `pfx` authenticate with the passwordless `~/.ssh/id_rsa` key (there is
NO ssh-agent in the tool environment - `SSH_AUTH_SOCK` is empty). `-o BatchMode=yes`
suppresses that interactive/key exchange and the connection stalls after printing
only the login banner - which reads as "host unreachable / hangs" and sends you down
a false "can't reach pfe/mac" rabbit hole (burned 2026-09-04, wasted several probes
before dropping BatchMode). So: plain `ssh mac_arm '<cmd>'` / `ssh pfx '<cmd>'`, no
BatchMode. Bound it with an OUTER `timeout N ssh ...` on the l1 side (never inside the
remote cmd - see the Mac `timeout` trap above), and give the FIRST proxied connection
room: use `timeout 45`-`60`, not 6-8s - the initial hop through the proxy/sfe is slow
and a short timeout kills it before auth completes (another false-negative source).
To diagnose an ssh that "hangs", run `ssh -v <host> true` and read the auth lines
(`Offering public key`, `Authenticated ... using "publickey"`, or `Permission denied
(...keyboard-interactive)`) rather than guessing.

## Running Non-Interactive Commands on l1 (Environment & ISIS Setup)

When executing remote commands on `l1` via `ssh l1 '<cmd>'`, bash runs
non-interactively without `$PS1`. Line 1 of `/home/oalexan1/.bashrc` on `l1` is:
```bash
[ -z "$PS1" ] && return # to not confuse scp and rsync
```
Because of this early return, `.bashrc` exits immediately: conda is not activated,
`ISISROOT`, `ISISDATA`, and `PROJ_DATA` remain unset, and `StereoPipeline/install/bin`
is missing from `PATH`.

The full environment is defined in `/home/oalexan1/.bashenv`. Always prepend
`source ~/.bashenv && ...` to any remote command requiring ASP tools, ISIS, GDAL,
or python:
```bash
ssh l1 'source ~/.bashenv && <cmd>' 2>/dev/null
```
Combining with `2>/dev/null` drops the login banner while keeping stdout clean.

## l1's login shell is zsh - it does NOT word-split unquoted `$var` (CRITICAL)

`ssh l1 '<cmd>'` runs `<cmd>` under oalexan1's login shell, which is **zsh**
(`$0` is `-/bin/zsh`, `$BASH_VERSION` empty). Unlike bash, **zsh does not
word-split an unquoted parameter expansion** - `NEW="a b c"; for t in $NEW` and
`tool $NEW` both pass the WHOLE string "a b c" as ONE word (IFS is irrelevant;
this is zsh default behavior, no `SH_WORD_SPLIT`). This silently feeds a
space-joined list to a program as a single argument. It burned us 2026-11-13:
`runs_to_golds.py $NEW` got one arg = all test names joined, the script built
`rm -rf <name1> <name2> .../gold`, and it deleted seven whole test directories
(recovered from git). MULTI-STAGE DEFENSE, use all of it:
  - **Run remote scripting under bash explicitly**, never the login zsh: either
    `ssh l1 'bash -c "..."'`, or scp a `#!/bin/bash` script and run it by path
    (`ssh l1 'bash /tmp/foo.sh'`). Do not rely on the interactive shell's
    splitting rules.
  - **Never pass a plain `$var` to a destructive or batch command.** Use LITERAL
    arguments (`tool ss_a ss_b ss_c`), or iterate with `"$@"` (which splits by
    element in both shells), or zsh's explicit `${=var}`.
  - A tool that builds a remove/copy from its argument must take ONE path per
    call and reject names with spaces/slashes (runs_to_golds.py now does, via
    pure-Python shutil ops - see asp-regressions).
