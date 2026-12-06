{
  lib,
  stdenv,
  cmake,
  gfortran15,
  raylib,
  fortran-raylib,
  makeWrapper,
  libGL,
  xorg,
}:

stdenv.mkDerivation {
  pname = "fboggle";
  version = "0.1";

  src = lib.cleanSource ./.;

  nativeBuildInputs = [
    cmake
    gfortran15
    makeWrapper
  ];

  buildInputs = [
    raylib
    fortran-raylib
  ];

  cmakeBuildType = "Release";

  doCheck = false;
  dontUseCmakeInstall = true;
  installPhase = ''
    runHook preInstall
    mkdir -p $out/bin
    install -m755 ../bin/fboggle ../bin/bogglegame $out/bin/
    # uncomment if you want the benchmark too:
    # install -m755 ../bin/bogglebenchmark $out/bin/
    runHook postInstall
  '';

  postFixup = ''
    wrapProgram $out/bin/bogglegame \
      --prefix LD_LIBRARY_PATH : ${
        lib.makeLibraryPath [
          libGL
          xorg.libX11
          xorg.libXcursor
          xorg.libXi
          xorg.libXrandr
          xorg.libXinerama
        ]
      }
  '';

  meta = {
    description = "A Fortran2018 implementation of the word game Boggle - word searcher and raylib game";
    platforms = [
      "x86_64-linux"
      "aarch64-linux"
      "aarch64-windows"
      "aarch64-darwin"
    ];
    mainProgram = "fboggle";
  };
}
