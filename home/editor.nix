{ config, lib, pkgs, ... }:

{
  programs.emacs = {
    enable = true;
    package = pkgs.emacs-pgtk;
    extraPackages = epkgs: [
      epkgs.eat
      epkgs.magit
      epkgs.nix-mode
      epkgs.org-roam
      epkgs.symbol-overlay
      epkgs.vterm
      # Tree-sitter grammars, installed into Emacs' own lib dir (already on
      # treesit-extra-load-path via the emacs wrapper) so they are found no
      # matter how Emacs is launched (sway, terminal, daemon). Previously
      # these were exposed via an EMACS_TREESIT_GRAMMAR_PATH session
      # variable, but sway's `exec emacs` never sourced the shell profile
      # that set it, so the grammars were invisible and typescript/tsx
      # syntax highlighting silently failed to load.
      (epkgs.treesit-grammars.with-grammars (g: with g; [
        tree-sitter-bash
        tree-sitter-cmake
        tree-sitter-cpp
        tree-sitter-css
        tree-sitter-dockerfile
        tree-sitter-go
        tree-sitter-hcl
        tree-sitter-html
        tree-sitter-java
        tree-sitter-javascript
        tree-sitter-json
        tree-sitter-make
        tree-sitter-markdown
        tree-sitter-markdown-inline
        tree-sitter-python
        tree-sitter-rust
        tree-sitter-sql
        tree-sitter-toml
        tree-sitter-tsx
        tree-sitter-typescript
        tree-sitter-xml
        tree-sitter-yaml
      ]))
    ];
  };

  # Complete Emacs configuration management via home-manager
  xdg.configFile."emacs" = {
    source = ../config/emacs;
    recursive = true;
  };
}
