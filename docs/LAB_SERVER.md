# MR Studio lab server

A lab can run MR Studio on one computer and let several people use it from their own browsers on the local network. The lab
server is the same engine, the same R scripts and the same R runtime as the desktop app, so a study run on the lab server gives
the same numbers as on a desktop computer. This was checked by running the sample study on a lab server and on the desktop app:
all 24 result tables were byte for byte identical, and the installation check of the sample study passed.

## How it works

- The administrator starts `lab_server.R` with a folder and a list of user names.
- Each user gets an engine of their own on their own port (8400, 8401, ... by default), with their own studies folder and
  settings: `<folder>/<user>/Studies` and `<folder>/<user>/settings`. Users never see each other's studies.
- At start the server prints one personal sign-in address per user, for example `http://labpc.local:8400/auth?t=...`.
  Give each address to its user only: it signs in as that user. The key in it is held only in the engines' memory. It is never
  written to a file and changes every time the server starts.
- Each user pastes their own OpenGWAS token in their session. It is kept only in that user's engine memory and is never stored.
  "Remember on this computer" is not offered on a lab server, because all engines run under one system account.
- Stopping the server (Ctrl+C, or closing its window) stops every engine.

## What differs from the desktop app

| Desktop app | Lab server |
| --- | --- |
| Show folder, Show study folder, Show the package folder | Download (.tar.gz), opened by Finder, Windows 10 and later, and every Linux |
| Open in RStudio, open the check script | Download the script |
| Check a package: choose a folder | Upload a reproducibility_capsule.zip, or type a path inside your own studies folder |
| User guide opens in the browser | The same offline guide, served by the engine |
| Notifications when a run finishes | Not available |
| Change the studies folder | Set by the administrator |
| Install the LD reference panel from a file on disk | Only the administrator, see below |

GWAS files are imported through the browser as usual (up to 2 GB per file).

## Shared reference files

The LD reference panels, LD scores and other reference downloads are kept once per system account and shared by all users of the
lab server. Install them once, before the users start:

- open the desktop app of MR Studio on the server, under the same system account that runs the lab server, and install them in
  Settings; or
- let the first user download a panel from their browser (Settings, LD reference panel). It is then there for everyone.

Users cannot remove shared reference files from the lab server.

## Requirements

- One computer on the lab network that stays on while people work. Turn off sleep in the system settings.
- Memory and processors: an idle engine takes about 150 MB. During a run an engine takes as much as the same run on a desktop
  computer. All users share the computer's processors and memory, and the lab server sets no limit on how many users run analyses
  at the same time, so size the computer for the number of users who run at once, or agree on turns in the lab.
- A trusted network. The lab server uses plain HTTP, so anyone who can watch the network traffic could read what passes between a
  browser and the server: the sign-in address, the OpenGWAS token a user pastes, and the study data shown or uploaded. Use it on
  the lab's own network or through the institute's VPN, never open to the internet. For encryption, put an HTTPS reverse proxy in
  front of it (then add the proxy's name with `--host`), or let each user reach it through an SSH tunnel.
- The firewall must allow incoming connections on the ports (8400 and up).

## Start on macOS

Install MR Studio as usual (it holds the R runtime). Then, in Terminal:

```bash
APP="/Applications/MR Studio.app/Contents/Resources"
R_HOME="$APP/runtime/lib/R" "$APP/runtime/lib/R/bin/exec/R" --no-echo --no-restore --vanilla \
  --file="$APP/engine/lab_server.R" --args --root "$HOME/MR Studio lab" --users alice,bob
```

The folder given with `--root` must exist. When macOS asks whether R may accept incoming network connections, allow it.

## Start on Windows

Install MR Studio as usual. Then, in Command Prompt, with the folder MR Studio was installed in (the one holding MR Studio.exe):

```bat
set APP=C:\Users\you\AppData\Local\MR Studio
set R_HOME=%APP%\runtime\Lib\R
"%R_HOME%\bin\x64\Rterm.exe" --no-echo --no-restore --vanilla --file="%APP%\engine\lab_server.R" --args --root D:\MRStudioLab --users alice,bob
```

When Windows Defender Firewall asks, allow Rterm on private networks.

## Start on Linux

There is no Linux installer yet, so the runtime is built the way the build pipeline builds it
(`.github/workflows/prototype.yml`):

1. Install micromamba and create the runtime: `micromamba create -p /opt/mrstudio/runtime -f prototype/ci/runtime.yml`.
2. Install the pinned MR packages into it: the step "Install the pinned MR packages into the runtime" of the workflow.
3. Put PLINK 1.9 in `prototype/engine/tools/plink/plink`: the pinned official Linux build named in `PLINK_PIN` in
   `prototype/engine/ld_core.R`, checked against its `linux_x86_64` checksum.
4. Start the server:

```bash
R_HOME=/opt/mrstudio/runtime/lib/R /opt/mrstudio/runtime/lib/R/bin/exec/R --no-echo --no-restore --vanilla \
  --file=prototype/engine/lab_server.R --args --root /srv/mrstudio --users alice,bob
```

Open the ports in the firewall, for example `sudo ufw allow 8400:8410/tcp`.

## Options

| Option | Meaning | Default |
| --- | --- | --- |
| `--root` | Folder holding one folder per user | required |
| `--users` | User names, separated by commas (letters, digits, `_` and `-`) | required |
| `--port` | Port of the first user; the next users get the next ports | 8400 |
| `--bind` | Network address to listen on; `127.0.0.1` keeps it on this computer only | 0.0.0.0 |
| `--host` | Names users type in the address, separated by commas, when the computer's own name and addresses are not right (for example behind a DNS alias) | the computer's name, its `.local` name and its network addresses |

The address a user types must use one of the names in `--host` (or the default names), so that a page from another site cannot
reach the engine.

## Troubleshooting

- A user cannot sign in after several attempts: after 10 failed sign-ins the engine refuses sign-ins for 10 minutes. Restarting
  the server ends the wait (and gives new addresses to everyone).
- "the engine did not start": see `<folder>/<user>/engine.log`.
- A port is in use: the user is skipped and the server says so. Start with another `--port`.
- A user lost their address: restart the server. Every user gets a new address.
