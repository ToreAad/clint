# The clint executable, built with SBCL from nixpkgs (no Qlot needed).
# debug = true builds clint-debug (debug policy, lazy Slynk) via build-debug.lisp.
{ lib, stdenv, sbcl, debug ? false }:
let
  pname = if debug then "clint-debug" else "clint";
  lisp = sbcl.withPackages (ps:
    [ ps.eclector ps.eclector-concrete-syntax-tree ] ++ lib.optional debug ps.slynk);
in
stdenv.mkDerivation {
  inherit pname;
  version = "0.1.0";

  src = lib.fileset.toSource {
    root = ../.;
    fileset = lib.fileset.unions [ ../clint.asd ../build.lisp ../build-debug.lisp ../src ];
  };

  nativeBuildInputs = [ lisp ];
  dontStrip = true; # stripping breaks the embedded SBCL core

  buildPhase = ''
    runHook preBuild
    export HOME=$TMPDIR
    sbcl --non-interactive --no-userinit --load ${if debug then "build-debug.lisp" else "build.lisp"}
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    install -Dm755 ${pname} $out/bin/${pname}
    runHook postInstall
  '';

  meta = {
    description = "Readability-oriented analyzer for Common Lisp source files";
    mainProgram = pname;
    license = lib.licenses.mit;
    platforms = sbcl.meta.platforms;
  };
}
