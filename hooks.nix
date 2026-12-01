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
    nixfmt = {
      enable = true;
      settings.width = 80;
    };
    statix = {
      enable = true;
      settings.ignore = [ "npins/*" ];
    };

    reuse.enable = true;

    gitleaks.enable = true;
    gitlint.enable = true;

    check-added-large-files.enable = true;
    check-case-conflicts.enable = true;
    check-merge-conflicts.enable = true;

    typos.enable = true;
  };
}
