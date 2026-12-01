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

  excludes = [ "^npins/" ];

  hooks = {
    deadnix.enable = true;
    nixfmt.enable = true;
    statix = {
      enable = true;
      settings.ignore = [ "npins/*" ];
    };

    reuse.enable = true;

    gitleaks.enable = true;

    typos.enable = true;
  };
}
