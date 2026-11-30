# SPDX-FileCopyrightText: 2026 Gaelan D'costa <gaelan@fastmail.ca>
# SPDX-License-Identifier: 0BSD

{
  sources ? import ./npins,
  system ? builtins.currentSystem,
}:
let
  pkgs = import sources.nixpkgs {
    inherit system;
  };
  hooks = import ./hooks.nix {
    inherit sources system;
  };
in
pkgs.mkShell {
  packages = [
    pkgs.npins
    pkgs.reuse
  ]
  ++ hooks.enabledPackages;

  shellHook = hooks.shellHook;
}
