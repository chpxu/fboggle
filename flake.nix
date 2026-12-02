{
  description = "Opinionated Flake for Fortran/Python/C/C++/JS Development";
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-parts.url = "github:hercules-ci/flake-parts/";
    devshell.url = "github:numtide/devshell/";
    import-tree.url = "github:denful/import-tree/";
    git-hooks-nix.url = "github:cachix/git-hooks.nix/";
    treefmt-nix.url = "github:numtide/treefmt-nix";
  };
  outputs =
    {
      flake-parts,
      import-tree,
      ...
    }@inputs:
    let
      imports = [
        (import-tree.match ".*/default\\.nix" [
          ./nix/languages
          ./nix/editors
        ])

        inputs.flake-parts.flakeModules.easyOverlay
        inputs.devshell.flakeModule
        inputs.treefmt-nix.flakeModule
        inputs.git-hooks-nix.flakeModule
      ];
    in
    flake-parts.lib.mkFlake
      {
        inherit inputs;
      }
      {
        inherit imports;
        systems = [
          "x86_64-linux"
          "aarch64"
        ];
        perSystem =
          {
            config,
            pkgs,
            system,
            ...
          }:
          let
            userConfig = import ./config.nix { inherit pkgs; };
          in
          {
            _module.args = {
              helper = import ./nix/helpers;
              pkgs = import inputs.nixpkgs {
                inherit system;
                config = { };
              };
            };
            imports = [ userConfig ]; # settings from config.nix defined by user

            devshells.default = {
              devshell.startup.git-hooks.text = config.pre-commit.installationScript;
              packages = [
                config.treefmt.build.wrapper
                config.pre-commit.settings.package # gives you the `pre-commit` command
              ]
              ++ config.pre-commit.settings.enabledPackages;
            };
            pre-commit.settings.hooks = {
              nixfmt.enable = true;
              flake-checker = {
                enable = true;
                before = [ "treefmt" ];
              };
              treefmt = {
                enable = true;
                package = config.treefmt.build.wrapper;
              };
            };
            treefmt = {
              package = pkgs.treefmt;
              flakeCheck = true;
              flakeFormatter = true;
              projectRootFile = "flake.nix";
              programs = {
                deadnix.enable = true;
                statix.enable = true;
                nixfmt.enable = true;
                nixf-diagnose.enable = true;
                yamlfmt.enable = true;
                json-sort-cli.enable = true;
                fprettify.enable = true;
              };

              settings = {
                global.excludes = [
                  "LICENSE"
                  "flake.lock"
                  "*/flake.lock"
                  ".envrc"
                  ".direnv/*"
                  "*/.gitignore"
                  ".github/*"
                  "Pictures/*"
                  "result/*"
                  "*.png"
                  "*.jpg"
                  "*.conf"
                  "*.ini"
                  "docs/fonts/*"
                  "**/*.conf"
                ];

                formatter = {
                  deadnix.priority = 1;
                  statix.priority = 2;
                  nixfmt = {
                    priority = 3;
                    strict = true;
                    indent = 4;
                  };
                  nixf-diagnose = {
                    priority = 99;
                  };
                  fprettify = {
                    options = [
                      "-S"
                      "-r"
                      "-i 4"
                    ];
                  };
                };
              };
            };
          };
        flake = {
          templates = {
            default = {
              description = ''
                Opinionated flake for sane and configurable developer environments
              '';
              path = ./.;
              welcomeText = ''
                Welcome to devflake. Edit config.nix to get started. See the README.md for more information.
              '';
            };
          };
        };
      };
}
