{
  lib,
  fetchurl,
  buildDunePackage,
  crunch,
  js_of_ocaml-compiler,
  magic-mime,
  yojson,
  dream,
  cmdliner,
  cohttp,
  cohttp-lwt-unix,
  lwt,
  brr,
  uri,
  ptime,
  astring,
  lwd,
  brr-lwd,
  alcotest,
  syndic,
}:

let
  # Vendored JS dependency; URL and hash come from the npm lock file
  phonon-lock =
    (lib.importJSON ./web/vendor/package-lock.json).packages."node_modules/phonon-tts";
  phonon-tts = fetchurl {
    url = phonon-lock.resolved;
    hash = phonon-lock.integrity;
  };
in
buildDunePackage (finalAttrs: {
  pname = "elfeed-offline";
  version = "0.1.1";

  src = with lib.fileset; toSource {
    root = ./.;
    fileset = gitTracked ./.;
  };

  postPatch = ''
    mkdir -p web/vendor/node_modules/phonon-tts
    tar -xzf ${phonon-tts} --strip-components=1 -C web/vendor/node_modules/phonon-tts
  '';

  nativeBuildInputs = [
    crunch
    js_of_ocaml-compiler
  ];

  propagatedBuildInputs = [
    dream
    cmdliner
    cohttp
    cohttp-lwt-unix
    lwt
    brr
    uri
    ptime
    astring
    lwd
    brr-lwd
    magic-mime
    # for elfeed-offline-generate-sample
    syndic
    yojson
  ];

  doCheck = true;
  checkInputs = [
    alcotest
  ];

  meta = {
    homepage = "https://github.com/punchagan/elfeed-offline";
    description = "Offline reading web interface for the Emacs RSS client Elfeed";
    license = lib.licenses.agpl3Only;
  };
})
