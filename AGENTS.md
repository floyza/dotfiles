# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

NixOS + home-manager flake configuration for several machines (`corvette`, `cruiser`, `dreadnought`), plus a Doom Emacs config.

## Commands

- Apply config to a machine: `sudo nixos-rebuild --flake '.#<system>' switch`
- Build/check without switching: `nixos-rebuild build --flake '.#<system>'` (or `nix flake check`)
- Update inputs: `nix flake update` (commits are typically just `flake.lock: update`)
- Format Nix: `nixfmt` (installed on dreadnought); not every file has been reformatted yet

Flakes only see git-tracked files, so a new file must be `git add`ed before a build will see it.

## Git commits

Group related changes into focused commits and split unrelated changes into separate commits. Write each commit message as a short, lowercase, one-line subject in the imperative mood. Use `<area>: <action>` when the change has a clear scope, as in `keepassxc: use xdg autostart` or `mini-schooner: enable os-prober`. A plain subject like `add codex` also fits the repo's style.

## Architecture

- `flake.nix` creates one `nixosConfiguration` for **each directory in `systems/`** (via `builtins.readDir`). Adding a machine means adding `systems/<name>/{configuration,hardware-configuration,home}.nix`; you don't need to edit the flake.
- Each system gets these modules: its own `configuration.nix` + `hardware-configuration.nix`, `common/settings.nix`, `common/configuration.nix`, `modules/japanese`, the slippi NixOS module, and home-manager with `common/home.nix` + `systems/<name>/home.nix` for user `gavin`.
- Each system also has its own ABOUT.txt that describes the hardware it runs on.
- All flake inputs go to every module through `specialArgs`/`extraSpecialArgs`, so modules can take `secrets`, `slippi`, `nixpkgs-unstable`, etc. as function arguments.
- **Per-machine data** lives in the `my.customData` option set, defined in `common/settings.nix` (audio sinks, primary display id/mode/fps, music directory, sway/i3 toggles). Systems set it in `configuration.nix`. Home-manager modules read it as `osConfig.my.customData` (by convention bound to `cfg`).
- `modules/` are **plain config fragments, not real NixOS modules with `enable` options**. You turn one on by adding it to `imports`. `modules/home/*` are home-manager fragments (zsh, sway), imported from `common/home.nix`. The others are NixOS-level.
- `packages/` holds custom derivations (aseprite, torzu, bespoke), wired in through the `update-overlays` overlay in `flake.nix`. That overlay is also where packages are pinned to `nixpkgs-unstable` (e.g. `claude-code`). The NUR and emacs-overlay overlays are applied as well.
- `secrets/` is a separate, git-ignored, non-flake input at the absolute path `/home/gavin/src/dotfiles/secrets`. Never commit its contents.
- `doom/` is symlinked out-of-store to `~/.config/doom` (`common/home.nix`). The link assumes the repo is checked out at `~/src/dotfiles`, and edits take effect without a rebuild. Doom itself is installed by hand into `~/.config/emacs`.
- `bin/` holds personal scripts (e.g. `sd`, a script-directory runner, with zsh completions in `bin/completions/`).
- `todo.org` tracks known cleanup items (e.g. making `my.customData` options optional, modularizing UEFI vs BIOS boot settings).
