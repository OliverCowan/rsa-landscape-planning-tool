# Deployment notes

How the app is run on a Linux server with Shiny Server behind nginx. Server-specific details (addresses, credentials, licence files) are deliberately not kept in this repository.

## Layout on the server

The app is deployed flat, one folder per app under `/srv/shiny-server/`:

```
/srv/shiny-server/<app>/
├── app.R          from R/app.R
├── www/           from R/www/
├── .here          so here::here() resolves to the app folder
├── data/app/      written by scripts/app_prep/ (about 0.9 GB)
└── weights/       from weights/
```

The app reads nothing else. Owner `shiny:shiny`, directories 755, files 644 (archives made on Windows often carry other permissions).

## R packages

The app needs prioritizr 9.x. If other apps on the same server need an older prioritizr, install the app's packages into a private library: `install_v5_lib.R` installs prioritizr 9.0.1 (and any too-old dependencies) into `/opt/R/lpt-v5-lib` only. If that folder exists, `app.R` puts it first on the library path and in `R_LIBS`, so the background solver processes use it too. Elsewhere the block has no effect.

The `gurobi` R package comes with the Gurobi installation, and the licence file is read from the standard location (for example `/etc/gurobi.lic`). Never commit a licence file.

## Deploying an update

1. On the workstation, from the repository root: `tar -czf lpt_app.tgz .here weights data/app R/app.R R/www`.
2. Copy the archive to the server, test it (`gzip -t`), and extract it to a staging folder.
3. Back up the current app folder, then copy in `data/app` (swap folders rather than overwrite in place), `weights`, `app.R` (from `R/app.R`) and `www/`.
4. Fix ownership and permissions (see above).
5. **Restart Shiny Server** (`systemctl restart shiny-server`). Do not rely on `restart.txt` alone: with `app_idle_timeout 0`, the old R process keeps running for existing sessions, so two copies of the app run side by side, each with its own solver process. That holds memory and, with a single-session Gurobi WLS licence, allows two solves at once.

## Solver processes and the licence

Solves run in a background process (`mirai`), one at a time (`MAX_CONCURRENT_SOLVES = 1`), because the WLS licence allows one session; later solves queue. A separate process draws the results map. If a solver process dies (for example killed for lack of memory), the app replaces it before the next solve and shows the user a plain message. `test_mirai_relaunch.R` checks this on the server.

Do not run the workflow solves (`07`, `08`) on a workstation with the same licence while the server may be solving.

## Memory

Boundary penalties add variables and constraints for every pair of neighbouring planning units in every zone, and the memory needed is the same for any BLM above 0. Measured on a 15 GB server: about 1.3 GB beyond the baseline for 106,465 planning units, about 4.6 GB for 131,574, and about 14 GB for 188,484 (close to the limit). `MAX_PU_FOR_BLM` in `app.R` (140,000) fixes the BLM at 0 above that size; raise it only after testing on a server with more memory. A solver process keeps the memory of its largest job, so expect each app copy to hold a few GB after BLM solves.

## nginx

Each public app has its own server block that proxies `/` to `http://localhost:3838/<app>/`, with TLS from Certbot. Shiny Server itself should listen on `127.0.0.1` only (`listen 3838 127.0.0.1;` in `/etc/shiny-server/shiny-server.conf`), so the apps are not reachable directly on port 3838. To switch the public site to a new app folder, change the `proxy_pass` path, run `nginx -t` and `systemctl reload nginx`; keep a copy of the old server block for rollback.

## Checks after deploying

- One province at BLM 0 (seconds) and at BLM 0.001 (about 1-2 minutes).
- A large province (for example Northern Cape): the BLM dropdown is disabled with a note.
- A custom area of interest upload, solve and download.
- Several solves at once from different browser sessions: later ones queue and complete.
- `free -h` during a BLM solve on the largest province where a BLM is allowed.
