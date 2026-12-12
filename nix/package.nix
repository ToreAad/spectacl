# The spectacl executable, built with SBCL from nixpkgs (no Qlot needed).
{ lib, stdenv, sbcl }:
let
  src = lib.fileset.toSource {
    root = ../.;
    fileset = lib.fileset.unions [ ../spectacl.asd ../build.lisp ../src ];
  };
in
stdenv.mkDerivation {
  pname = "spectacl";
  version = "0.1.0";
  inherit src;

  nativeBuildInputs = [ sbcl ];
  dontStrip = true; # stripping breaks the embedded SBCL core

  buildPhase = ''
    runHook preBuild
    export HOME=$TMPDIR
    export CL_SOURCE_REGISTRY="$PWD//"
    sbcl --non-interactive --no-userinit --load build.lisp
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    install -Dm755 spectacl $out/bin/spectacl
    runHook postInstall
  '';

  meta = {
    description = "Stateless CLI for querying and updating a running Slynk image";
    mainProgram = "spectacl";
    license = lib.licenses.mit;
    platforms = sbcl.meta.platforms;
  };
}
