# SPDX-License-Identifier: AGPL-3.0-or-later
# SPDX-FileCopyrightText: 2026 Dietrich Daroch

{ pkgs, config, ... }:

let
  # Emacs runs against a project-local HOME so it cannot load the user's
  # Chemacs/Spacemacs configuration, packages, or Nix profile site-lisp.
  # This applies only to Emacs (and its child processes); git and the other
  # tools in the dev shell keep the user's HOME.
  emacs-home = "${config.env.DEVENV_ROOT}/.devenv/emacs/home";

  # package-lint is a development-only Emacs package used by `just lint'.
  emacs-with-packages =
    (pkgs.emacsPackagesFor pkgs.emacs).emacsWithPackages
      (epkgs: [ epkgs.package-lint ]);

  emacs-env = ''
    export HOME="${emacs-home}"
    export XDG_CONFIG_HOME="$HOME/.config"
    export XDG_DATA_HOME="$HOME/.local/share"
    export XDG_CACHE_HOME="$HOME/.cache"
    export XDG_STATE_HOME="$HOME/.local/state"
    export XDG_RUNTIME_DIR="$HOME/run"
    export NIX_PROFILES=""
    unset EMACSLOADPATH EMACSNATIVELOADPATH
    mkdir -p "$XDG_CONFIG_HOME" "$XDG_DATA_HOME" "$XDG_CACHE_HOME" \
      "$XDG_STATE_HOME" "$XDG_RUNTIME_DIR"
    chmod 700 "$XDG_RUNTIME_DIR"
  '';

  emacs = pkgs.writeShellApplication {
    name = "emacs";
    runtimeInputs = [ pkgs.coreutils ];
    text = ''
      ${emacs-env}
      exec ${emacs-with-packages}/bin/emacs "$@"
    '';
  };

  emacsclient = pkgs.writeShellApplication {
    name = "emacsclient";
    runtimeInputs = [ pkgs.coreutils ];
    text = ''
      ${emacs-env}
      exec ${emacs-with-packages}/bin/emacsclient "$@"
    '';
  };
in
{
  packages = [
    pkgs.git

    emacs
    emacsclient
    pkgs.emacs-lsp-booster

    pkgs.buck2
    pkgs.just
    pkgs.reuse
  ];
}
