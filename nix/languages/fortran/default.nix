{ lib, inputs, ... }:
let
  t = lib.types;
in
{
  perSystem =
    {
      pkgs,
      pkgsOlder,
      config,
      helper,
      system,
      ...
    }:
    let
      cfg = config.languages.fortran;
      minGCC = 9;
      maxGCC = 15;
    in
    {
      options.languages.fortran = {
        enable = lib.mkEnableOption "Enable Fortran in the environment.";

        gfortran = lib.mkOption {
          type = t.submodule {
            options = {
              version = lib.mkOption {
                # You may wish to use an older nixpkgs commit (e.g. 25.05) and change these so it works with your needs
                # NixOS 25.05 is the last version to support GCC 9 - 12. This is included in this flake for backwards compat.
                type = t.ints.between minGCC maxGCC;
                default = maxGCC;
                description = "The gfortran version to use. Defaults to GCC ${toString maxGCC}. NixOS 25.05 is the last version to support gfortran 9 through to 12.";
              };
            };
          };
          default = {
            version = 15;
          };
          description = "The gfortran version to use.";
        };
        fprettify = lib.mkOption {
          default = {
            enable = true;
          };
          type = t.submodule {
            options = {
              enable = lib.mkOption {
                type = t.bool;
                default = true;
              };
              package = lib.mkOption {
                type = t.package;
                default = pkgs.fprettify;
                description = "The fprettify package to use.";
              };
            };
          };
        };
        debugger = lib.mkOption {
          type = t.package;
          default = pkgs.gdb;
          description = "The debugger to use.";
        };
      };

      config = lib.mkIf cfg.enable {
        devshells.fortran =
          _:
          let
            selectGCC = helper.selectFromOlderPkgsInt {
              inherit pkgs pkgsOlder;
              packageName = "gfortran";
              versionCriterion = 13;
              versionConfig = cfg.gfortran.version;
            };
          in
          {
            devshell = {
              name = "fortran";
            };
            packages =
              with pkgs;
              [
                fortran-fpm
                fortls
                raylib
                cmake
                gnumake

                inputs.fortran-raylib.packages.${system}.default
              ]
              ++ [
                cfg.debugger
                selectGCC

                config.treefmt.build.wrapper
              ]
              # We add a python environment
              ++ lib.optionals cfg.fprettify.enable [
                cfg.fprettify.package
                # (pkgs."python${config.languages.python.version}".withPackages (_: finalPythonPackages))
              ];

            commands = [
              {
                name = "build";
                command = ''
                   if [ ! -d "build" ]; then
                      mkdir build
                  else
                    echo 'y' | rm -r "$PWD/build/"
                  fi
                  cmake -S . -B build/ -D CMAKE_BUILD_TYPE=Release -DCMAKE_EXPORT_COMPILE_COMMANDS=1
                  cmake --build build -j 
                '';
                help = "Build fBoggle project.`";
              }
              {
                name = "debugbuild";
                command = ''
                  if [ ! -d "build" ]; then
                      mkdir build
                  else
                    echo 'y' | rm -r "$PWD/build/"
                  fi
                  cmake -S . -B build/ -D CMAKE_BUILD_TYPE=Debug -DCMAKE_EXPORT_COMPILE_COMMANDS=1 -DENABLE_DEBUG=1

                  cmake --build build
                '';
                help = "Build fBoggle in Debug mode.";
              }
              {
                name = "vg";
                command = ''
                  valgrind --trace-children=yes --track-fds=yes --track-origins=yes --leak-check=full --show-leak-kinds=all ./build/train_data_processor
                '';
                help = "Run valgrind with full leak checking and tracking.";
              }
              {
                name = "fboggle";
                command = ''
                  ./build/fboggle
                '';
                help = "Run fboggle inside build directory.";
              }
              {
                name = "doc";
                command = ''
                  echo "Due to Nix EROFS issues, ford does not directly work here. Switch to the Python environment `nix develop .#python` which calls FORD via uvx" 
                '';
                help = "Build project documentation with FORD";
              }
            ];
            env =
              let
                fraylib = inputs.fortran-raylib.packages.${system}.default;
              in
              [
                {
                  name = "LD_LIBRARY_PATH";
                  prefix = "$DEVSHELL_DIR/lib:${fraylib}/lib";
                }
                {
                  name = "LDFLAGS";
                  eval = "-L$DEVSHELL_DIR/lib:${fraylib}/lib";
                }
                {
                  name = "LIBRARY_PATH";
                  eval = "-L$DEVSHELL_DIR/lib:${fraylib}/lib";
                }
                {
                  name = "C_INCLUDE_PATH";
                  prefix = "$DEVSHELL_DIR/include:${fraylib}/include/libfortran-raylib";
                }
                {
                  name = "PKG_CONFIG_PATH";
                  prefix = "${pkgs.zlib.dev}/share/pkgconfig:$DEVSHELL_DIR/lib/pkgconfig";
                }
                {
                  name = "CMAKE_PREFIX_PATH";
                  prefix = "${fraylib}:${pkgs.raylib}:$CMAKE_PREFIX_PATH";
                }
              ];
          };
      };
    };
}
