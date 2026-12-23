{ pkgs, ... }:

{
  packages = with pkgs; [
    git

    emacs
    emacs-lsp-booster

    buck2

    starlark-rust
    starpls
  ];
}
