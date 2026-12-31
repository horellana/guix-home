# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

Personal **GNU Guix Home** configuration for a Wayland/Sway desktop. It is declarative: a single Scheme file (`home-config.scm`) defines packages, Shepherd services, mcron jobs, environment variables, shell aliases, and the mapping of every dotfile into `$HOME`.

## Applying / testing changes

There is no build or test suite. The only way to apply and validate changes is to reconfigure the home environment:

```bash
guix home reconfigure home-config.scm
# alias defined in this config (also runs `guix pull` first):
guix-home-update
```

A reconfigure either succeeds (new generation activated) or fails with a Guile/Guix error — that error *is* the test feedback. To preview without activating, `guix home build home-config.scm` evaluates and builds the config without touching the live profile.

Roll back a bad generation with `guix home roll-back`; list generations with `guix home list-generations`.

## Critical architecture fact: dotfiles are store symlinks

The `dotfiles` and `guix-emacs-config` services (in `home-config.scm`) map files like `sway/sway.conf` → `~/.config/sway/config` using `local-file`. After activation these targets are **read-only symlinks into `/gnu/store`**.

Consequences when editing:
- Edit the source file in this repo (e.g. `sway/sway.conf`, `waybar/config`, `emacs/init.el`), **then `guix home reconfigure`**. Editing the `~/.config/...` symlink target directly is impossible (read-only store) and would be overwritten anyway.
- Adding a new dotfile is two steps: create the file here **and** add a `(".path/in/home" ,(local-file "dir/file"))` entry to the `dotfiles` simple-service list.
- The directory names here (`sway/`, `waybar/`, …) are arbitrary repo organization; the actual destination path is whatever the `dotfiles` entry says, not the directory name.

`emacs/init.el` is the exception in spirit: Emacs *packages* are installed via Guix (`my-emacs-packages`), but configuration is plain `use-package` in `init.el`. A generated `guix-config.el` (built by `guix-emacs-config`) injects store paths (e.g. the PlantUML jar) so `init.el` can reference store artifacts without hardcoding paths.

## External dependencies (config will not evaluate without them)

- None outside this repo: `home-config.scm` adds its own `guix-packages/` directory to the load path (derived from `(current-filename)`, so it works from any cwd). That directory holds `my-packages/` (`claude-code`, `kotlin-lsp`, `kotlin-ts-mode`, `opencode`) and `my-scripts/` (`set-wallpaper`, exporting `random-wallpaper` / `random-wallpaper-script`). The old `~/guix-packages` copy is no longer read.
- **nonguix channel** is declared via `home-channels-service-type` and is required for `google-chrome-stable`, `(nongnu packages mozilla)` and the `claude-code` package (it uses `(nonguix licenses)`). Channel changes only take effect after a `guix pull`, not just a home reconfigure.

Package definitions live in `guix-packages/my-packages/` and Guix reads them from there directly. Each file's header comment documents how to bump the version/hash; for `claude-code` use `scripts/update-claude-code.sh` instead of editing by hand.

`emacs-pgtk-damage` is `emacs-pgtk` plus a local patch, inheriting version and hash so it follows Guix updates. After every new Emacs version, or if the patch stops applying, follow the header of `guix-packages/my-packages/emacs-pgtk-damage.scm`. It is used in both `my-emacs-packages` and `emacs-native-comp`; the two must always name the same Emacs or the packages' `.eln` files are not loaded.

`wallpaper-downloader` is the other shape: a `package` defined inline in `home-config.scm` whose `source` is `(local-file "scripts/wallpaper-downloader" #:recursive? #t)`. Prefer that one for code that only this config uses; `guix-packages/my-packages/` is for definitions that wrap something external (a npm tarball, a JetBrains archive, an upstream git repo).

## Package organization

Packages are grouped into `define`d lists (`my-dev-packages`, `my-wm-packages`, `my-utils-packages`, `my-emacs-packages`, etc.) and `append`ed in the final `home-environment`. Add a package to the relevant list rather than the top-level append.

## Services worth knowing

Defined inline in `home-config.scm`:
- **swayidle** (`my-swayidle-service`): a hand-rolled `home-shepherd-service` with `auto-start? #f`. It discovers `SWAYSOCK` dynamically and runs lock/dpms/suspend timeouts. The lock action is `random-wallpaper-lock`, a `program-file` Guile script that picks a random image per output from `~/images/wallpapers/4k`. After a suspend it also runs `sway/wake-outputs` (bound to `Mod+Shift+F12` too), which retries turning the screens on; log in `~/.local/state/wake-outputs.log`. The lock script calls `setsid` so that restarting swayidle does not kill swaylock; without a live locker sway stays red until a new `swaylock` starts.
- **pipewire / wireplumber / pipewire-pulse**: three Shepherd services started manually (this config does not use a desktop service that bundles them).
- **mcron jobs**: rotate the wallpaper every 15 min (`random-wallpaper-job`), download fresh 4K wallpapers from the Wallhaven API every hour (`wallpaper-downloader-job` for nature/space, `wallpaper-downloader-anime-job` at minute 10) and classify them (`wallpaper-classify-job`), all CLI flags passed from `home-config.scm`. The downloads take at most 10 and 5 new images per run into `~/images/wallpapers-inbox`, not into the rotation (`~/images/wallpapers/4k`).
- **wallpaper-classify** (`wallpaper-classify-job`, minute 20, a process separate from the downloader): trains one model per theme on the votes each run and moves only confident inbox images to `4k`. It never rejects; the rest wait for a vote. For a theme with fewer than 20 votes of either class or an out-of-fold AUC below 0.65 it approves nothing. `--keep` in `home-config.scm` sets strictness (0.5 = about half of the images the user likes get through; higher is more permissive) and `--keep-for THEME=X` overrides it for one theme. A theme is whatever `--theme` the download used, stored in the `themes` table; images without one are `general`. Give a new kind of image its own `--theme`: on 2026-12-26 the user liked 75% of nature/space but 24% of anime, and a single model approved almost no anime (2% of the liked ones).
- **wallpaper-review**: a bash alias (passes the paths to the package's command of the same name) that opens the local voting page on `127.0.0.1:8765`; votes move files to `4k` or `~/images/wallpapers-rejected`. Auto-approved images carry no vote, so they still show up there ("Ya en uso") and a wrong one can be voted out. `Mod+Shift+N` in sway (`wallpaper-dislike`) votes down the wallpaper currently shown, even if it was liked before, and rotates it. Keep the inbox and rejected directories siblings of `~/images/wallpapers`, never inside it, because `random-wallpaper` walks that directory recursively.
- **Wallpaper state and model**: `~/.local/share/wallpapers/wallpapers.db` (SQLite) holds seen ids, which prevent re-downloads, and the votes the classifier trains on. It is mutable user data that Guix neither manages nor rolls back; do not delete it. `~/.cache/wallpapers/embeddings.npz` is disposable. `wallpapers.db.lock` coordinates the processes that move files; anything else that moves these images should go through `store.py`. The model is the SigLIP 2 vision ONNX, pinned by commit and hash as `wallpapers-model`.
- **Classifier baseline** (measured 2026-12-25, 233 votes: 164 liked, 69 disliked; 5-fold out-of-fold): AUC about 0.81, and at keep 0.5 about 6-8% of disliked images get through. That was optimistic: on the next batch of nature/space (2026-12-26), a model trained only on earlier votes let through 36%, so judge it by new batches, not only by cross-validation. For comparison, colour/texture features alone gave 0.68 and CLIP ViT-B/32 0.78; combining CLIP with SigLIP did not help.
- **gpg-agent** with SSH support and `pinentry-gnome3`; **openssh** host config; **bash** service holds all aliases (`warp-on/off/status`, `steam`, the `*-update` aliases) plus `bashrc` snippets for direnv, gpg-agent and Claude Code.
- **claude-statusline** and **claude-tmux-plugin**: `home-activation-service-type` services that run `scripts/claude-statusline-setup.py` and `scripts/claude-marketplace-setup.py` on every reconfigure to write store paths (the status line command, the `claude-tmux-integrations` marketplace) into `~/.claude/settings.json`. They merge the JSON idempotently, so a user-edited `settings.json` survives. This is the pattern to copy when something needs *mutable* state in `$HOME` that a read-only store symlink cannot provide.

When editing a Shepherd service, remember the gexp/staging split: `#$(file-append pkg "/bin/x")` resolves a store path at build time, `#~(...)` is runtime code. Mixing them up is the most common failure mode in this file.

## Rule: every app follows the same theme

Every graphical app must match the desktop theme. When adding or configuring an app, theme it too; if it does not read GTK themes, copy the palette into its own config (as `mako/config` and `wofi/style.css` do).

- **Theme:** Flat-Remix-GTK-Blue-Darkest, pushed to pure black. Icons: Flat-Remix-Blue-Dark. Font: Noto Sans 11.
- **Palette:** background `#000000`, raised surfaces (popovers, inputs, cards) `#111111`, borders/separators `#222222`, text `#e0e0e0`, dimmed text `#7d7d7c`, accent `#2777ff`.
- **Where it lives:** `gtk/gtkrc-2.0` + `gtk/gtk3.ini` + `gtk/gtk3.css` (GTK2/3), `gtk/libadwaita.css` → `~/.config/gtk-4.0/gtk.css` (libadwaita and plain GTK4), `gtk/99_gtk-theme.gschema.override` (GSettings defaults), `mako/config`, `wofi/style.css`, `waybar/style.css`, `tmux/tmux.conf`, `swaylock/config` (error red `#bf1717`, Flat-Remix's own).

Pitfalls already paid for:
- **Never set `GTK_THEME`.** Even pointing at a theme without `gtk-4.0`, it breaks libadwaita (Nautilus). For the same reason the local theme `Flat-Remix-Darkest-GTK3` deliberately ships only `gtk-2.0`/`gtk-3.0`: libadwaita also loads a `gtk-4.0` it finds via the portal's `gtk-theme`.
- There is no dconf: GTK3/4 and `xdg-desktop-portal-gtk` read theme/icons from GSettings *defaults*, which is why the `.gschema.override` package exists, and `GSETTINGS_SCHEMA_DIR` is set because Guix wrappers prepend their own schemas to `XDG_DATA_DIRS`. `settings.ini` alone is ignored on Wayland.
- GTK2 (e.g. pinentry's gtk2 fallback) only looks in `~/.themes`, not `XDG_DATA_DIRS`.
- Session env changes (`home-environment-variables-service-type`) need a sway re-login; the tmux server and the portals keep the old environment until restarted.
- Chrome only follows the theme via its own "GTK" appearance setting, which lives in Chrome's mutable profile and is set by hand.

## Conventions

- **Commit and push after every completed task, without asking.** Once a change is applied (`guix home reconfigure` succeeded) and verified, commit it and push straight to `master` (the only branch; no PRs). This is the user's standing authorization for this repo and overrides the global "ask before pushing" default. One commit per task, Conventional Commits in Spanish (`feat(gtk): …`, `fix(emacs): …`). Commits are GPG-signed, so pinentry may prompt the user.

- This file is read on a system where `git` lives in the user profile; it may not be on `PATH` in every non-login shell — invoke via full path or a login shell if a bare `git` fails.
- `.gitignore` excludes `*.db` (zathura's SQLite progress DB), Emacs lock/autosave junk (`*#*#`) and Rust build output (`target/`, `src/rust_out`).
- `scripts/` holds helper code that is *not* a dotfile: `claude-statusline.py`, `claude-statusline-setup.py` and `claude-marketplace-setup.py` (used by the activation services above) and `wallpaper-downloader/`, a Python package with its own `manifest.scm` + `.envrc` (direnv drops you into `guix shell`; `python3 -m pytest` for tests).
