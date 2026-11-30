# SPDX-FileCopyrightText: 2026 Gaelan D'costa <gaelan@fastmail.ca>
# SPDX-License-Identifier: 0BSD

{
  sources,
  system,
}:
let
  gh = import "${sources.git-hooks}/nix" {
    inherit (sources) nixpkgs;
    inherit system;
  };
in
gh.run {
  src = ./.;

  hooks = {
    nixfmt.enable = true;
  };
}
