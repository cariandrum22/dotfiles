{
  lib,
  buildNpmPackage,
  fetchurl,
  importNpmLock,
  nodejs_22,
  versionCheckHook,
}:

buildNpmPackage rec {
  pname = "even-terminal";
  version = "0.8.1";

  src = fetchurl {
    url = "https://registry.npmjs.org/@evenrealities/even-terminal/-/even-terminal-${version}.tgz";
    hash = "sha256-VPFMXoH8f4APRHn4Y2hy5+L14m7TJ74cTW88e6oCD3U=";
  };

  nodejs = nodejs_22;
  npmDeps = importNpmLock { npmRoot = ./.; };
  inherit (importNpmLock) npmConfigHook;

  patches = [ ./bind-interface.patch ];

  postPatch = ''
    cp ${./package.json} package.json
    cp ${./package-lock.json} package-lock.json
  '';

  dontNpmBuild = true;
  doInstallCheck = true;
  nativeInstallCheckInputs = [ versionCheckHook ];

  meta = {
    description = "AI coding terminal for Even Realities smart glasses";
    homepage = "https://www.npmjs.com/package/@evenrealities/even-terminal";
    license = lib.licenses.unfree;
    mainProgram = "even-terminal";
    platforms = lib.platforms.unix;
  };
}
